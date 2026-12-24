# A captures the filtered annotation rows. B always uses the current query.
baseline <- reactiveVal(NULL)
capture_settings <- function() {
  setNames(lapply(config_keys,function(k) input[[k]]),config_keys)
}
observeEvent(input$pin,{
  baseline(list(rows=filtered(),cfg=capture_settings()))
})
observeEvent(input$unpin,baseline(NULL))
observeEvent(input$demo,{
  clear()
  updateSelectInput(session,"scope",selected="*")
  updateSelectInput(session,"mode",selected="full")
  updateSelectInput(session,"method",selected="all")
  updateSelectInput(session,"compareUnit",selected="donor")
  updateSelectInput(session,"diffKind",selected="diff")
  updateTextInput(session,"diffSearch",value="")
  cfg <- list(scope="*",mode="base",method="all",sample="*",chr="*",kind="*",effect="*",
              depth=0,vaf=c(0,100),query="",onlyHits=FALSE,lo=1,hi=max(chr_sizes))
  baseline(list(rows=sql_dataset("base","all")$v,cfg=cfg))
})
observeEvent(input$region,{
  b <- bounds()
  req(diff(b)>0)
  clear(track_chr())
  updateSelectInput(session,"scope",selected=map_key())
  updateNumericInput(session,"lo",value=max(1,b[1]))
  updateNumericInput(session,"hi",value=b[2])
  updateTabsetPanel(session,"page",selected="records")
})
output$hasBaseline <- renderText(if(is.null(baseline())) "no" else "yes")
outputOptions(output,"hasBaseline",suspendWhenHidden=FALSE)
# Explicitly collapse transcript rows without dropping alternative gene symbols.
collapse_keys <- function(v,unit) {
  key <- switch(unit,donor=c("donor","id"),sample=c("sample_id","id"),id="id")
  cols <- c("id","donor","sample_id","symbol","chr","pos","ref","alt")
  x <- distinct(v[,cols])
  x$group <- if(unit=="id") x$id else paste(x[[key[1]]],x$id,sep="/")
  out <- distinct(x,group,.keep_all=TRUE)
  repeated <- unique(x$group[duplicated(x$group)])
  if(length(repeated)) {
    z <- x[x$group %in% repeated,]
    idx <- split(seq_len(nrow(z)),z$group)
    for (field in c("symbol","sample_id","donor")) {
      values <- vapply(idx,function(i) paste(sort(unique(z[[field]][i])),collapse=", "),character(1))
      out[[field]][match(names(idx),out$group)] <- unname(values)
    }
  }
  out
}
difference <- reactive({
  req(baseline(),input$compareUnit)
  left <- collapse_keys(baseline()$rows,input$compareUnit)
  right <- collapse_keys(filtered(),input$compareUnit)
  full_join(left,right,by=c("group","id","chr","pos","ref","alt"),suffix=c("_A","_B")) %>%
    mutate(status=case_when(is.na(donor_A)~"B",is.na(donor_B)~"A",TRUE~"both")) %>%
    arrange(match(chr,chroms),pos,id)
})
output$diffSummary <- renderUI({
  if(is.null(baseline())) return(NULL)
  d <- difference()
  n <- as.numeric(table(factor(d$status,levels=c("A","both","B"))))
  a <- baseline()$cfg
  b <- capture_settings()
  fields <- c(scope="Donör",mode="Küme",method="Teknik",sample="Örnek",chr="Kromozom",effect="Sonuç",
              kind="Tür",depth="Derinlik",vaf="VAF",query="Arama",onlyHits="ClinVar",lo="Başlangıç",hi="Bitiş")
  changes <- names(fields)[vapply(names(fields),function(k) !isTRUE(all.equal(a[[k]],b[[k]])),logical(1))]
  display <- function(v) {
    text <- paste(v,collapse="–")
    switch(text,"*"="Tümü","full"="Genişletilmiş","base"="Orijinal","all"="WGS + WXS",
           "TRUE"="Evet","FALSE"="Hayır",if(nzchar(text)) text else "—")
  }
  div(class="contrastBox",
    div(class="diffGrid",lapply(1:3,function(i)
      div(c("Yalnız A","Ortak","Yalnız B")[i],strong(fmt(n[i]))))),
    div(class="stackBar",lapply(1:3,function(i) tags$span(style=sprintf("width:%.3f%%",100*n[i]/max(1,sum(n)))))),
    p(paste("A =",fmt(n[1]+n[2])," · B =",fmt(n[2]+n[3])," · Jaccard",
            if(nrow(d)) sprintf("%.2f%%",100*n[2]/nrow(d)) else "—")),
    if(!length(changes)) p("Filtreler aynı. B için arama seçeneklerini değiştirin.") else
      div(class="changes",lapply(changes,function(k) tags$span(fields[[k]]," · ",display(a[[k]])," → ",display(b[[k]])))),
    p("Ortaklık yalnızca seçili birime göre belirlenir. Aynı mutasyonun anotasyonları farklı olabilir. Kimliğe tıklayarak iki kümedeki kayıtları inceleyin."))
})
diff_rows <- reactive({
  v <- difference()
  key <- req(input$diffKind)
  if(key=="diff") v <- filter(v,status!="both") else if(key!="all") v <- filter(v,status==key)
  q <- toupper(trimws(input$diffSearch))
  if(nzchar(q)) v <- v[grepl(q,toupper(paste(v$id,v$symbol_A,v$symbol_B)),fixed=TRUE),]
  v
})
diff_page <- reactiveVal(1)
diff_pages <- reactive(max(1,ceiling(nrow(diff_rows())/8)))
observeEvent(diff_rows(),diff_page(1),priority=10)
observeEvent(input$diffPrev,diff_page(max(1,diff_page()-1)))
observeEvent(input$diffNext,diff_page(min(diff_pages(),diff_page()+1)))
output$diffPosition <- renderText(paste(diff_page(),"/",diff_pages()))
output$diffCount <- renderText(paste(fmt(nrow(diff_rows())),"karşılaştırma kaydı"))
output$diffCsv <- csv_download("karsilastirma",diff_rows)
output$diffRows <- renderUI({
  v <- diff_rows()
  validate(need(nrow(v)>0,"Bu grupta kayıt yok."))
  ix <- intersect(seq_len(nrow(v)),(diff_page()-1)*8+seq_len(8))
  make_table(c("Grup","Mutasyon","Konum","Alel","Gen A","Gen B","Örnek A","Örnek B"),
    lapply(ix,function(i) {
      r <- v[i,]
      open <- tags$button(class="pick",onclick=sprintf("Shiny.setInputValue('detailPick',%d,{priority:'event'})",i),r$id)
      list(switch(r$status,A="Yalnız A",B="Yalnız B",both="Ortak"),open,paste0(r$chr,":",r$pos),
           paste(r$ref,"→",r$alt),coalesce(r$symbol_A,"—"),coalesce(r$symbol_B,"—"),
           coalesce(r$sample_id_A,"—"),coalesce(r$sample_id_B,"—"))
    }))
})
observeEvent(input$detailPick,{
  i <- input$detailPick
  req(is.numeric(i),length(i)==1,i>=1,i<=nrow(diff_rows()))
  row <- diff_rows()[i,]
  part <- function(v,label) {
    v <- filter(v,id==row$id)
    if(input$compareUnit=="sample") v <- filter(v,sample_id==coalesce(row$sample_id_A,row$sample_id_B))
    if(input$compareUnit=="donor") v <- filter(v,donor==coalesce(row$donor_A,row$donor_B))
    if(!nrow(v)) return(p(label," · Kayıt yok"))
    div(h3(paste(label,"·",nrow(v),"anotasyon")),div(class="scroll limited",
      make_table(c("Donör","Örnek","Gen","Transkript","Sonuç","VAF","Derinlik"),
      lapply(seq_len(nrow(v)),function(j) list(v$donor[j],v$sample_id[j],v$symbol[j],
        v$transcript[j],v$effect[j],sprintf("%.2f%%",100*v$vaf[j]),v$depth[j])))))
  }
  showModal(modalDialog(title=paste(row$id,"·",row$chr,":",row$pos),
    part(baseline()$rows,"A"),part(filtered(),"B"),size="l",easyClose=TRUE,footer=modalButton("Kapat")))
})
