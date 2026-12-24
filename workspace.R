# Loaded in the authenticated session. The store rechecks roles and ownership.
is_admin <- identity$role=="admin"
can_write <- identity$role!="viewer"
stamp <- function(x) if(is.null(x)) "—" else format(as.POSIXct(x,origin="1970-01-01",tz="UTC"),
                                                    "%d.%m.%Y %H:%M:%S",tz="Europe/Istanbul")
events <- c("Başarılı giriş"="success","Hatalı giriş"="failed","Engellenen giriş"="blocked",
            "Çıkış"="logout","Zaman aşımı"="timeout","İlk kurulum"="setup",
            "Hesap oluşturuldu"="add","Yetki güncellendi"="update","Parola yenilendi"="reset",
            "Parola değişti"="password","Parola değişimi başarısız"="password_failed",
            "Oturumlar sonlandırıldı"="revoke","Güvenlik ayarları"="policy","Kilit açıldı"="unlock")
event_badge <- function(code) tags$span(class=paste("eventTag",code),names(events)[match(code,events)])
notify_result <- function(ans,text=NULL) {
  if(!isTRUE(ans$ok)) showNotification(ans$error,type="error",duration=6)
  else if(!is.null(text)) showNotification(text,type="message")
  isTRUE(ans$ok)
}
history <- reactiveVal(list())
users <- reactiveVal(list())
refresh_users <- function() {
  result <- call_store("users")
  if(notify_result(result)) users(result$items)
  result$policy
}
audit_index <- reactiveVal(0)
audit_refresh <- reactiveVal(0)
refresh_log <- function() audit_refresh(isolate(audit_refresh())+1)
profile_panel <- function() tabPanel("Profil",value="profile",
  div(class="prefBody",
    div(class="notice",strong(identity$name),"  ·  ",role_label(identity$role),
        p(if(is_admin) "Analiz, indirme, özel notlar, hesap yönetimi ve işlem geçmişi."
          else if(can_write) "Analiz, veri indirme ve kişisel notlar."
          else "Analiz ve görüntüleme. Dosya indirme ve not düzenleme kapalı.")),
    h3("Parolamı değiştir"),
    p("En az 12 karakter kullanın. Değişiklik diğer oturumlarınızı sonlandırır."),
    div(class="prefFields",passwordInput("oldSecret","Mevcut parola"),
        passwordInput("newSecret","Yeni parola"),passwordInput("repeatSecret","Yeni parola tekrarı")),
    actionButton("changeSecret","Parolayı değiştir",class="primary"),
    h3("Son 25 hesap hareketim"),div(class="scroll limited",uiOutput("history"))))
accounts_panel <- function() tabPanel("Hesaplar",value="users",
  div(class="prefBody",
    div(class="tools",h3("Kullanıcılar"),actionButton("refreshUsers","Yenile",icon=icon("sync"))),
    div(class="scroll limited",uiOutput("accounts")),
    div(class="prefSplit",
      div(h3("Hesap ekle"),textInput("addName","Kullanıcı adı",placeholder="örn. arastirmaci"),
          field("addRole","Rol",roles,"viewer"),passwordInput("addSecret","İlk parola · en az 12 karakter"),
          actionButton("createUser","Hesap oluştur",class="primary")),
      div(h3("Hesap yönetimi"),uiOutput("accountChoice"),uiOutput("accountEditor")))))
permissions_panel <- function(policy) tabPanel("Güvenlik",value="security",
  div(class="prefBody",h3("Rol yetkileri"),
    div(class="scroll",make_table(c("İşlem",names(roles)),list(
      list("Analiz ve karşılaştırma","✓","✓","✓"),list("Veri indirme","✓","✓","—"),
      list("Kendi notlarını yönetme","✓","✓","—"),list("Kendi parolasını değiştirme","✓","✓","✓"),
      list("Hesaplar ve güvenlik","✓","—","—"),list("Tüm girişleri inceleme","✓","—","—")))),
    h3("Oturum ve giriş sınırları"),
    div(class="prefFields",
      numericInput("idleMinutes","Hareketsizlik (dk)",policy$minutes,5,180),
      numericInput("maxAttempts","Hatalı giriş sınırı",policy$attempts,3,10),
      numericInput("lockMinutes","Bekleme (dk)",policy$cooldown,1,60)),
    p("Aynı kullanıcı adı için bekleme süresi içindeki hatalar sayılır. Başarılı giriş sayacı sıfırlar."),
    actionButton("savePolicy","Güvenliği kaydet",class="primary")))
database_panel <- function() tabPanel("Veritabanı",value="database",
  div(class="prefBody",
    div(class="notice",strong(icon("database")," Genom veritabanı · SQLite ",metadata$summary$version),
      p("database/genome.sqlite3 · Salt okunur · GRCh37"),
      p("Hesaplar, işlem geçmişi ve notlar ayrı bir veritabanında tutulur.")),
    h3("Analiz kapsamı"),
    p("Seçili üç donör için tüm senaryolar gösterilir. Anotasyon ve mutasyon sayıları farklı sayım birimlerine dayanır."),
    div(class="scroll",tableOutput("databaseCounts")),
    h3("İçe aktarılan tablolar"),
    p("Kaynak satır sayıları, donör ve kromozom filtrelerinden önceki değerlerdir."),
    div(class="scroll",make_table(c("SQL tablosu","Kaynak dosya","Satır"),
      lapply(seq_len(nrow(metadata$sources)),function(i) {
        r <- metadata$sources[i,]
        list(strong(r$name),r$filename,fmt(r$rows))
      })))))
log_panel <- function() tabPanel("Giriş ve işlem kaydı",value="log",
  div(class="prefBody",uiOutput("auditStats"),
      div(class="tools",textInput("logQuery","Kullanıcı ara"),field("logEvent","İşlem",c("Tümü"="*",events)),
          actionButton("refreshAudit","Yenile",icon=icon("sync"))),
      p("Saat dilimi İstanbul. Başarısız girişlerde denenen kullanıcı adı gösterilir."),
      div(class="scroll",uiOutput("auditRows")),
      div(class="pager",actionButton("logPrev","Önceki"),textOutput("logPosition"),actionButton("logNext","Sonraki"))))
observeEvent(input$settings,{
  result <- call_store("history")
  if(!notify_result(result)) return()
  history(result$items)
  panels <- list(profile_panel())
  if(is_admin) {
    policy <- refresh_users()
    req(policy)
    audit_index(0)
    refresh_log()
    panels <- c(panels,list(accounts_panel(),permissions_panel(policy),log_panel(),database_panel()))
  }
  showModal(modalDialog(title=tagList(icon("gear")," Çalışma alanı ayarları"),
    div(class="prefs",do.call(tabsetPanel,c(panels,list(id="prefTab")))),
    footer=modalButton("Kapat"),size="l",easyClose=FALSE))
})
output$history <- renderUI(make_table(c("Tarih · İstanbul","İşlem","Ayrıntı"),
  lapply(history(),function(r) list(stamp(r$ts),event_badge(r$event),r$detail))))
observeEvent(input$changeSecret,{
  if(!identical(input$newSecret,input$repeatSecret)) {
    showNotification("Yeni parolalar eşleşmiyor.",type="error")
    return()
  }
  ans <- call_store("password",old=input$oldSecret,password=input$newSecret)
  if(notify_result(ans,"Parola değiştirildi.")) {
    for(id in c("oldSecret","newSecret","repeatSecret")) updateTextInput(session,id,value="")
    history(call_store("history")$items)
  }
})

if(is_admin) {
  output$databaseCounts <- renderTable(sql_scenarios("*"),digits=0)
  observeEvent(input$refreshUsers,refresh_users())
  output$accounts <- renderUI(make_table(c("Kullanıcı","Rol","Durum","Oluşturma","Son giriş"),
    lapply(users(),function(r) list(strong(r$name),role_label(r$role),if(r$enabled) "Aktif" else "Pasif",
                                    stamp(r$created),stamp(r$last_login)))))
  output$accountChoice <- renderUI({
    keys <- setdiff(vapply(users(),function(x) x$name,character(1)),c(identity$name,"admin"))
    if(!length(keys)) return(p("Yönetilebilir başka hesap bulunmuyor."))
    field("targetAccount","Hesap",keys,keys[1])
  })
  selected_account <- reactive({
    x <- Filter(function(r) identical(r$name,input$targetAccount),users())
    req(length(x)==1)
    x[[1]]
  })
  output$accountEditor <- renderUI({
    r <- selected_account()
    tagList(field("editRole","Rol",roles,r$role),checkboxInput("enabled","Hesap aktif",r$enabled==1),
      p("Değişiklikler bu hesabın açık oturumlarını sonlandırır."),
      div(class="actions",actionButton("updateUser","Kaydet",class="primary"),
          actionButton("revokeUser","Oturumları kapat")),
      tags$details(tags$summary("Parola yenile"),passwordInput("resetSecret","Yeni parola · en az 12 karakter"),
                   actionButton("resetUser","Parolayı yenile")))
  })
  manage <- function(op,target,...) {
    ans <- call_store(op,target=target,...)
    if(notify_result(ans,"İşlem tamamlandı.")) {
      refresh_users()
      refresh_log()
      for(id in c("addSecret","resetSecret","addName")) updateTextInput(session,id,value="")
    }
  }
  observeEvent(input$createUser,manage("add",input$addName,role=input$addRole,password=input$addSecret))
  observeEvent(input$updateUser,manage("update",selected_account()$name,role=req(input$editRole),enabled=isTRUE(input$enabled)))
  observeEvent(input$resetUser,manage("reset",selected_account()$name,password=req(input$resetSecret)))
  observeEvent(input$revokeUser,manage("revoke",selected_account()$name))
  observeEvent(input$savePolicy,{
    vals <- c(input$idleMinutes,input$maxAttempts,input$lockMinutes)
    if(length(vals)!=3 || any(!is.finite(vals)) || any(vals%%1!=0)) {
      showNotification("Tam sayı girin.",type="error")
      return()
    }
    ans <- call_store("policy",minutes=vals[1],attempts=vals[2],cooldown=vals[3])
    if(notify_result(ans,"Güvenlik ayarları kaydedildi.")) refresh_log()
  })
  observeEvent(input$refreshAudit,refresh_log())
  observeEvent(list(input$logQuery,input$logEvent),audit_index(0))
  audit <- reactive({
    req(input$prefTab=="log",input$logEvent)
    audit_refresh()
    ans <- call_store("audit",event=input$logEvent,search=input$logQuery,offset=audit_index()*20)
    req(notify_result(ans))
    ans
  })
  observeEvent(input$logPrev,audit_index(max(0,audit_index()-1)))
  observeEvent(input$logNext,if((audit_index()+1)*20<audit()$total) audit_index(audit_index()+1))
  output$logPosition <- renderText(paste(audit_index()+1,"/",max(1,ceiling(audit()$total/20)),"·",audit()$total,"kayıt"))
  output$auditStats <- renderUI({
    counts <- audit()$counts
    div(h3("Son 24 saat"),div(class="diffGrid",lapply(c("success","failed","blocked"),function(code)
      div(event_badge(code),strong(if(is.null(counts[[code]])) 0 else counts[[code]])))))
  })
  output$auditRows <- renderUI({
    x <- audit()$items
    if(!length(x)) return(p("Eşleşen hareket yok."))
    make_table(c("Tarih","Kullanıcı","İşlem","Ayrıntı"),lapply(x,function(r)
      list(stamp(r$ts),r$actor,event_badge(r$event),r$detail)))
  })
}


if(can_write) {
  notes <- reactiveVal(list())
  editing <- reactiveVal(0)
  reload_notes <- function() {
    x <- call_store("notes")
    if(notify_result(x)) notes(x$items)
  }
  page_names <- c(home="Genel bakış",map="Genom haritası",records="Varyantlar",clinical="Gen ve ClinVar")
  current_context <- function() {
    list(page=input$page, filters=capture_settings(), gene=input$targetGene,
         symbol=input$symbol, focus=input$focus, zoom=input$zoom, window=input$window,
         effects=as.list(input$effects),layers=as.list(input$layers), svType=input$svType)
  }
  describe <- function(ctx) {
    f <- ctx$filters
    detail <- switch(ctx$page,clinical=ctx$gene,map=if(ctx$focus!="*") paste("Chr",ctx$focus) else "",
                     records=paste(if(f$chr!="*") paste("Chr",f$chr) else "",f$query), "")
    paste(page_names[[ctx$page]],"·",if(f$scope=="*") "Tüm kohort" else f$scope,"·",
          if(f$mode=="full") "Genişletilmiş" else "Orijinal",detail)
  }
  observeEvent(input$notebook,{
    reload_notes()
    editing(0)
    showModal(modalDialog(title=tagList(icon("book")," Araştırma notlarım"),
      div(class="prefs",
        p("Notlar yalnızca size görünür. Yeni notlara sayfa ve filtreler eklenir. A/B karşılaştırma belleği kaydedilmez."),
        div(class="notice",textOutput("noteContext")),
        textInput("noteTitle","Başlık",width="100%",placeholder="Örn. KRAS incelemesi"),
        textAreaInput("noteBody","Not",width="100%",rows=4,placeholder="Gözlem, soru veya sonraki adım…"),
        div(class="actions",actionButton("saveNote","Kaydet",class="primary"),actionButton("newNote","Yeni not")),
        tags$hr(),div(class="tools",textInput("noteSearch","Notlarda ara"),field("noteScope","Klasör",c("Notlar"="open","Arşiv"="archive"),"open")),
        uiOutput("noteList")),
      footer=modalButton("Kapat"),size="l",easyClose=FALSE))
  })
  lookup <- function(id) {
    match <- Filter(function(x) x$id==id,notes())
    req(length(match)==1)
    match[[1]]
  }
  parse_context <- function(n) jsonlite::fromJSON(n$context,simplifyVector=TRUE)
  output$noteContext <- renderText({
    if(editing()==0) paste("Yeni not ·",describe(current_context()))
    else paste("Düzenleniyor ·",describe(parse_context(lookup(editing()))))
  })
  clear_note <- function() {
    editing(0)
    updateTextInput(session,"noteTitle",value="")
    updateTextAreaInput(session,"noteBody",value="")
  }
  observeEvent(input$newNote,clear_note())
  observeEvent(input$saveNote,{
    result <- call_store("save",id=editing(),title=input$noteTitle,body=input$noteBody,
                         context=current_context())
    if(notify_result(result,"Not kaydedildi.")) {
      clear_note()
      reload_notes()
      updateTextInput(session,"noteSearch",value="")
    }
  })
  note_button <- function(id,action,label) {
    tags$button(class="btn btn-default",onclick=sprintf(
      "Shiny.setInputValue('noteAction',{id:%d,action:'%s'},{priority:'event'})",id,action),label)
  }
  output$noteList <- renderUI({
    req(input$noteScope)
    query <- tolower(trimws(input$noteSearch))
    items <- Filter(function(x) (x$archived==1)==(input$noteScope=="archive") &&
      grepl(query,tolower(paste(x$title,x$body,describe(parse_context(x)))),fixed=TRUE),notes())
    if(!length(items)) return(p("Bu görünümde not yok."))
    tagList(lapply(items,function(x) div(class="noteCard",
      h3(if(x$pinned) icon("thumbtack"),x$title),
      p(stamp(x$updated)," · ",describe(parse_context(x))),
      div(class="noteText",x$body),
      div(class="actions",
        note_button(x$id,"open","Analizi aç"),note_button(x$id,"edit","Düzenle"),
        note_button(x$id,"pin",if(x$pinned) "Sabitlemeyi kaldır" else "Sabitle"),
        note_button(x$id,"archive",if(x$archived) "Geri al" else "Arşivle")))))
  })
  observeEvent(input$noteAction,{
    a <- input$noteAction
    n <- lookup(a$id)
    if(a$action=="edit") {
      editing(n$id)
      updateTextInput(session,"noteTitle",value=n$title)
      updateTextAreaInput(session,"noteBody",value=n$body)
      session$sendCustomMessage("noteFocus",TRUE)
    } else if(a$action %in% c("pin","archive")) {
      if(notify_result(call_store(a$action,id=n$id))) {
        if(a$action=="archive" && editing()==n$id) clear_note()
        reload_notes()
      }
    } else if(a$action=="open") {
      ctx <- parse_context(n)
      cfg <- ctx$filters
      for(k in names(allowed)) updateSelectInput(session,k,selected=cfg[[k]])
      for(k in c("depth","vaf")) updateSliderInput(session,k,value=cfg[[k]])
      for(k in c("lo","hi")) updateNumericInput(session,k,value=cfg[[k]])
      updateTextInput(session,"query",value=cfg$query)
      updateCheckboxInput(session,"onlyHits",value=cfg$onlyHits)
      if(isTruthy(ctx$gene)) choose_gene(ctx$gene)
      for(k in c("symbol","focus","svType")) updateSelectInput(session,k,selected=ctx[[k]])
      for(k in c("zoom","window")) updateSliderInput(session,k,value=ctx[[k]])
      updateSelectizeInput(session,"effects",selected=as.character(ctx$effects))
      updateCheckboxGroupInput(session,"layers",selected=as.character(ctx$layers))
      baseline(NULL)
      updateTabsetPanel(session,"page",selected=ctx$page)
      removeModal()
    }
  })
}
