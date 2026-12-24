storage_dir <- tools::R_user_dir("PACA-AU-Genome","data")
roles <- c("Yönetici"="admin","Araştırmacı"="researcher","İzleyici"="viewer")
role_label <- function(role) names(roles)[match(role,roles)]
db_call <- function(op,...,token="",folder=storage_dir) {
  tryCatch({
    python <- Sys.which("python")
    stopifnot(nzchar(python))
    result <- tempfile()
    on.exit(unlink(result),add=TRUE)
    payload <- jsonlite::toJSON(list(op=op,token=token,folder=folder,result=result,...),
                                auto_unbox=TRUE,null="null")
    con <- pipe(paste(shQuote(python),"-I access.py"),open="w")
    writeLines(base64enc::base64encode(charToRaw(enc2utf8(payload))),con)
    close(con)
    jsonlite::read_json(result,simplifyVector=FALSE)
  },error=function(e) list(ok=FALSE,error="Yerel depolamaya erişilemedi. Python kurulumunu kontrol edin."))
}

login_view <- function(create) {
  div(class="entry",
    div(class="entryIntro",div(class="eyebrow","ICGC   /   PACA-AU     •     GRCh37"),
      h1("Pankreas kanseri",tags$br(),"genom analizi"),
      p("Genom haritasından tek bir varyanta kadar veriyi inceleyin ve iki analizin sonuçlarını karşılaştırın."),
      div(class="entryArt", lapply(1:46,function(i) {
        y <- sin(i*pi/12)
        tags$span(style=sprintf("height:%.1f%%;opacity:%.2f",4+abs(y)*82,.6+.35*cos(i*pi/12)))
      })),tags$small("Süleyman Demirel Üniversitesi · Bilgisayar Mühendisliği")),
    div(class="entryForm",icon("fingerprint"),h2(if(create) "İlk kurulum" else "Araştırmacı girişi"),
        strong("Osama Burak Elhalid"),
        p(if(create) "İlk yönetici hesabı için 12–128 karakterlik bir parola belirleyin." else "Çalışma alanını açmak için hesabınızla giriş yapın."),
        textInput("username","Kullanıcı adı",value=if(create) "admin" else "",width="100%"),
        passwordInput("pass","Parola",width="100%"),
        if(create) passwordInput("confirm","Parola tekrarı",width="100%"),
        div(role="alert",textOutput("loginError")),
        actionButton("enter",if(create) "Parolayı belirle ve aç" else "Giriş yap",icon=icon("arrow-right")),
        p("Yerel çalışma alanı · Eğitim amaçlı kullanım")))
}


secure_server <- function(input,output,session,research_server) {
  init <- db_call("init")
  if(!isTRUE(init$ok)) {
    output$workspace <- renderUI(div(class="wrap box",init$error))
    return()
  }
  create <- init$setup
  output$workspace <- renderUI(login_view(create))
  message <- reactiveVal("")
  output$loginError <- renderText(message())
  entered <- FALSE
  observeEvent(input$enter,{
    if(entered) return()
    if(create && !identical(input$pass,input$confirm)) {
      message("Parolalar eşleşmiyor.")
      return()
    }
    result <- db_call(if(create) "setup" else "login",username=input$username,password=input$pass)
    updateTextInput(session,"pass",value="")
    if(create) updateTextInput(session,"confirm",value="")
    if(!isTRUE(result$ok)) {
      message(result$error)
      return()
    }
    entered <<- TRUE
    opened <- TRUE
    identity <- list(name=result$name,role=result$role,policy=result$policy)
    finish <- function() {
      if(!opened) return()
      opened <<- FALSE
      db_call("logout",token=result$token)
      session$reload()
      later::later(function() if(!session$isClosed()) session$close(),delay=1)
    }
    session$onSessionEnded(function() if(opened) db_call("logout",token=result$token))
    call_store <- function(op,...) {
      if(!opened) return(list(ok=FALSE,error="Oturum kapalı."))
      answer <- db_call(op,...,token=result$token)
      if(identical(answer$error,"expired")) finish()
      answer
    }
    output$workspace <- renderUI(research_ui(identity))
    research_server(input,output,session,identity,call_store)
    observeEvent(input$logout,finish())
    observeEvent(input$presence,call_store("touch"))
    observe({
      invalidateLater(15000,session)
      if(opened && !isTRUE(call_store("check")$ok)) finish()
    })
  })
}

