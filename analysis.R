# Session-local analyses. All data are derived from the active study selection.
output$studyInfo <- renderText({
  paste(fmt(nrow(current())), "mutasyon  · ", fmt(nrow(annotations())), "anotasyon")
})
active_samples <- reactive(subset_donor(dataset()$obs, req(input$scope)))
quality <- reactive({
  active_samples() %>% group_by(donor, sample_id, strategy) %>%
    summarise(mutations = n(), median_depth = median(depth),
      depth_under_30 = sum(depth < 30), median_vaf_pct = round(100*median(vaf),2),
      missing_vaf = sum(is.na(vaf)), untested = sum(verification == "not tested"),
      .groups = "drop")
})
output$qc <- renderTable({
  setNames(quality(), c("Donör","Örnek","Teknik","Mutasyon","Medyan derinlik",
                        "Derinlik < 30","Medyan VAF (%)","Eksik VAF","Test edilmemiş"))
},digits=2)
output$qcCsv <- csv_download("ornek_kalitesi",quality)
output$audit <- renderUI({
  v <- annotations()
  div(class="notice",strong("Kapsam ve sınırlamalar"),
      p(paste(fmt(nrow(active_samples())-nrow(current())), "ek örnek gözlemi aynı donör ve mutasyon kimliğini taşır.",
              fmt(sum(v$gene=="")), "anotasyonda gen kimliği bulunmaz.")),
      p("Genişletilmiş küme intron anotasyonlarını da içerir. Her iki kümede MT dışlanır. WGS seçimi küçük mutasyonları ve bunlara bağlı analizleri filtreler. Kopya sayısı ve yapısal bağlantılar ayrı dosyalardan gelir."),
      p("30 okuma yalnızca betimsel bir eşiktir. Kayıtların doğrulama alanı 'not tested' olarak işaretlidir. Üç donörle popülasyon sıklığı veya klinik etki çıkarılamaz."))
})

# Six substitution classes, using the pyrimidine as reference.
spectrum <- reactive({
  x <- current() %>% filter(type == types[[1]])
  flip <- x$ref %in% c("A","G")
  complement <- function(z) ifelse(flip,chartr("ACGT","TGCA",z),z)
  x$change <- paste0(complement(x$ref),">",complement(x$alt))
  x %>% count(donor,change) %>% group_by(donor) %>%
    mutate(percent = round(100*n/sum(n),2)) %>% ungroup()
})
output$spectrumCsv <- csv_download("baz_profili",spectrum)
output$spectrum <- renderUI({
  x <- spectrum()
  tagList(lapply(unique(x$donor),function(key) {
    z <- subset_donor(x,key)
    div(class="profile", strong(key),
        div(class="mini",lapply(seq_len(nrow(z)),function(i) {
          div(title=paste(z$n[i],"mutasyon"),tags$b(paste0(z$percent[i],"%")),
              tags$span(style=sprintf("height:%.2fpx",1.4*z$percent[i])),z$change[i])
        })))
  }))
})
output$overlap <- renderUI({
  v <- dataset()$v
  key <- req(input$unit)
  tagList(lapply(combn(donor_ids,2,simplify=FALSE),function(pair) {
    group <- function(d) setdiff(unique(subset_donor(v,d)[[key]]),c("",NA_character_))
    a <- group(pair[1]); b <- group(pair[2])
    same <- length(intersect(a,b)); total <- length(union(a,b))
    pct <- 100*same/total
    div(class="pair",div(class="tools",strong(paste(pair,collapse=" × ")),strong(sprintf("%.3f%%",pct))),
        div(class="meter",tags$span(style=sprintf("width:%.4f%%",pct))),
        p(paste(fmt(same),"ortak /",fmt(total),"birleşim")))
  }),p("Gen hesabı, tüm anotasyonlardaki boş olmayan Ensembl kimliklerini kullanır. Ortak gen, aynı mutasyon anlamına gelmez."))
})

coding <- c("missense_variant","synonymous_variant","stop_gained","stop_lost","start_lost",
            "frameshift_variant","inframe_deletion","inframe_insertion")
output$matrixNote <- renderUI({
  if (input$matrixMode == "coding") tags$details(tags$summary("Dahil edilen sonuçlar"),paste(coding,collapse=", "))
})
matrix_data <- reactive({
  v <- annotations() %>% filter(gene != "")
  if (req(input$matrixMode) == "coding") v <- filter(v,effect %in% coding)
  v <- distinct(v,donor,id,gene,symbol)
  ranked <- v %>% group_by(gene,symbol) %>%
    summarise(donors = n_distinct(donor), events = n(), .groups = "drop") %>%
    arrange(desc(donors), desc(events),symbol) %>% head(req(input$topN))
  for (d in sort(unique(v$donor))) {
    ranked[[d]] <- tabulate(match(v$gene[v$donor==d],ranked$gene),nbins=nrow(ranked))
  }
  ranked
})
output$matrixCsv <- csv_download("gen_matrisi",matrix_data)
output$geneMatrix <- renderUI({
  x <- matrix_data()
  keys <- names(x)[-(1:4)]
  peak <- max(unlist(x[keys]))
  make_table(c("Gen",keys,"Donör","Mutasyon"),lapply(seq_len(nrow(x)),function(i) {
    button <- tags$button(class="pick",onclick=sprintf("Shiny.setInputValue('matrixPick',%d,{priority:'event'})",i),x$symbol[i])
    cells <- lapply(keys,function(key) {
      n <- x[[key]][i]
      div(class="cell",style=sprintf("background:rgba(6,132,134,%.3f);color:%s",
        if (n==0) 0.04 else 0.22+0.78*n/peak, if(n/peak>.6) "white" else "#133653"),n)
    })
    c(list(button),cells,list(x$donors[i],x$events[i]))
  }))
})

choose_gene <- function(key) updateSelectizeInput(session,"targetGene",choices=gene_choices,
                                                   selected=key,server=TRUE)
choose_gene("KRAS")
observeEvent(input$matrixPick,{
  choose_gene(matrix_data()$symbol[input$matrixPick])
  updateTabsetPanel(session,"page",selected="clinical")
})
gene_data <- reactive(annotations() %>% filter(symbol == req(input$targetGene)))
output$geneCsv <- csv_download("gen",gene_data)
output$geneSummary <- renderUI({
  v <- gene_data()
  validate(need(nrow(v)>0,"Bu kapsamda gen kaydı yok. Donör veya veri kümesini değiştirin."))
  div(class="notice",strong(paste(input$targetGene," · ",paste(unique(v$gene),collapse=", "))),
      p(paste(n_distinct(v$donor),"donör ·",nrow(unique_events(v)),"mutasyon ·",
              n_distinct(v$transcript[v$transcript!=""]),"transkript ·",nrow(v),"anotasyon")),
      p(paste("Sonuçlar",paste(sort(unique(v$effect)),collapse=", "))),
      lapply(unique(v$gene),function(id) tags$a(href=paste0("https://grch37.ensembl.org/Homo_sapiens/Gene/Summary?g=",id),
        target="_blank",rel="noopener",paste(id,"↗ "))))
})
output$geneTable <- renderTable({
  v <- gene_data()
  req(nrow(v)>0)
  v %>% group_by(donor,sample_id,id,chr,pos,ref,alt,depth,vaf) %>%
    summarise(Protein=paste(unique(protein[protein!=""]),collapse=", "),
              ClinVar=ifelse(any(hit),"Var","—"),.groups="drop") %>%
    transmute(Donör=donor,Örnek=sample_id,Mutasyon=id,Konum=paste0(chr,":",pos),
              Alel=paste(ref,"→",alt),Protein,Derinlik=depth,VAF=sprintf("%.2f%%",vaf*100),ClinVar)
})
observeEvent(input$openGene,{
  clear(query=paste0("=",req(input$targetGene)))
  updateTabsetPanel(session,"page",selected="records")
})

output$evidence <- renderUI({
  v <- observations(filtered())
  validate(need(nrow(v)>0,"Filtreleri genişleterek dağılımı görüntüleyin."))
  hist_ui <- function(values,breaks,title) {
    counts <- hist(values,breaks=breaks,plot=FALSE,include.lowest=TRUE)$counts
    div(strong(title),div(class="histogram",lapply(seq_along(counts),function(i) {
      div(title=paste(breaks[i],"–",breaks[i+1],":",counts[i]),
          tags$span(style=sprintf("height:%.2f%%",100*counts[i]/max(counts))),
          tags$small(if (i==length(counts) && is.infinite(tail(breaks,1))) "180+" else breaks[i+1]))
    })))
  }
  tagList(p(paste(fmt(nrow(v)),"örnek-mutasyon çifti · Medyan VAF",sprintf("%.2f%%",100*median(v$vaf)),
                  "· Medyan derinlik",median(v$depth))),
          div(class="two",hist_ui(100*v$vaf,seq(0,100,10),"VAF (%) · üst sınır"),
              hist_ui(v$depth,c(seq(0,180,20),Inf),"Okuma derinliği · üst sınır")))
})

track_chr <- reactive(if (req(input$focus)=="*") "1" else input$focus)
bounds <- reactive(round(chr_sizes[match(track_chr(),chroms)]*req(input$window)/100))
segments <- reactive({
  b <- bounds()
  genome_query('SELECT * FROM segments WHERE donor=? AND chr=? AND "end">=? AND start<=? ORDER BY rowid',
               map_key(),track_chr(),b[1],b[2])
})
output$segmentCsv <- csv_download("segment",segments)
output$track <- renderUI({
  x <- segments()
  b <- bounds()
  validate(need(diff(b)>0,"Aralık uçları farklı olmalıdır."),need(nrow(x)>0,"Bu aralıkta segment yok."))
  coord <- function(v) 100*(v-b[1])/diff(b)
  tagList(p(paste(map_key(),"· Kromozom",track_chr(),"·",fmt(b[1]),"–",fmt(b[2]),"bp ·",nrow(x),"segment")),
    div(class="track",lapply(c(0,2,4,6,8),function(y) div(class="tick",style=sprintf("bottom:%d%%",y*12),y)),
      lapply(seq_len(nrow(x)),function(i) {
        a <- max(0,coord(x$start[i])); z <- min(100,coord(x$end[i]))
        tags$span(title=paste(fmt(x$start[i]),"–",fmt(x$end[i]),"·",x$copies[i],"kopya"),
          style=sprintf("left:%.4f%%;width:%.4f%%;bottom:%d%%",a,z-a,12*x$copies[i]))
      })),p("Dikey eksen kopya sayısıdır. Üzerine gelerek segmentin tam sınırlarını görebilirsiniz."))
})
sv <- reactive({
  v <- subset_donor(links,map_key())
  if (req(input$focus)!="*") v <- filter(v,a==input$focus | b==input$focus)
  if (req(input$svType)!="*") v <- filter(v,label==input$svType)
  v
})
output$linkCsv <- csv_download("baglantilar",sv)
output$linkTable <- renderTable({
  validate(need(nrow(sv())>0,"Bu seçimde bağlantı yok."))
  sv() %>% transmute(Donör=donor,Tür=label,Başlangıç=paste0(a,":",x),Bitiş=paste0(b,":",y),
                     Mesafe=ifelse(a==b,fmt(abs(y-x)),"Kromozomlar arası"))
})


scenarios <- reactive(sql_scenarios(req(input$scope)))
output$scenarios <- renderTable(scenarios(),digits=0)
output$scenarioCsv <- csv_download("duyarlilik",scenarios)
paired <- reactive({
  v <- active_samples() %>% select(donor,id,sample_id,depth,vaf,strategy)
  inner_join(filter(v,strategy=="WGS"),filter(v,strategy=="WXS"),
             by=c("donor","id"),suffix=c("_WGS","_WXS")) %>%
    mutate(delta_pp=100*(vaf_WGS-vaf_WXS))
})
output$pairedCsv <- csv_download("eslesmis",paired)
output$pairedView <- renderUI({
  v <- paired()
  validate(need(nrow(v)>0,"Eşleşme yok. WGS + WXS ile tüm kohortu veya DO32887 donörünü seçin."))
  rho <- cor(v$vaf_WGS,v$vaf_WXS,method="spearman")
  div(class="two",
      div(class="scatter",div(class="diagonal"),
          tags$b(class="ylabel","WXS · VAF (%)"),tags$b(class="xlabel","WGS · VAF (%)"),
          lapply(seq(0,100,25),function(i) tagList(
            tags$small(style=sprintf("bottom:%d%%;right:102%%",i),i),
            tags$small(style=sprintf("left:%d%%;top:101%%",i),i))),
          lapply(seq_len(nrow(v)),function(i){
            label <- sprintf("%s · WGS %.1f%% / WXS %.1f%%",v$id[i],v$vaf_WGS[i]*100,v$vaf_WXS[i]*100)
            tags$button(title=label,'aria-label'=label,
              style=sprintf("left:%.3f%%;bottom:%.3f%%",100*v$vaf_WGS[i],100*v$vaf_WXS[i]),
              onclick=sprintf("Shiny.setInputValue('pairPick','%s',{priority:'event'})",v$id[i]))
          })),
      div(class="pairedInfo",strong(paste(unique(v$donor),"·",nrow(v),"ortak mutasyon")),
        p(paste("WGS",unique(v$sample_id_WGS)," / WXS",unique(v$sample_id_WXS))),
        h3(sprintf("Spearman ρ = %.3f",rho)),
        p(sprintf("Medyan fark (WGS − WXS) %.2f yüzde puan.",median(v$delta_pp))),
        p("Kesikli çizgi eşit oranları gösterir. Korelasyon sıralamayı ölçer. Örnekler farklı olduğu için farklar yalnızca dizileme tekniğine bağlanamaz. Bu sonuç sadece iki örnekte de gözlenen mutasyonları kapsar."),
        downloadButton("pairedCsv","CSV indir",class="export")))
})
observeEvent(input$pairPick,{
  updateSelectInput(session,"scope",selected="DO32887")
  clear(query=input$pairPick)
  updateTabsetPanel(session,"page",selected="records")
})

allowed <- list(scope=c("*",donor_ids),mode=c("full","base"),method=c("all","WGS"),
                sample=c("*",sample_ids),chr=c("*",chroms),
                kind=c("*",unname(types)),effect=c("*",effects),orderBy=c("pos","vaf","depth","gene"))
config_keys <- c(names(allowed),"lo","hi","depth","vaf","query","onlyHits")
output$config <- downloadHandler(filename="PACA-AU.json",content=function(path){
  allow_export()
  cfg <- capture_settings()
  jsonlite::write_json(cfg,path,auto_unbox=TRUE,pretty=TRUE)
})
observeEvent(input$restoreConfig,{
  tryCatch({
    f <- input$restoreConfig
    stopifnot(f$size < 32768)
    cfg <- jsonlite::parse_json(paste(readLines(f$datapath,warn=FALSE,encoding="UTF-8"),collapse=""),
                                simplifyVector=TRUE)
    if(is.null(cfg$lo) && is.null(cfg$hi)) {cfg$lo <- 1; cfg$hi <- max(chr_sizes)}
    scalar <- function(x) length(x)==1 && !is.na(x)
    stopifnot(is.list(cfg),setequal(names(cfg),config_keys),
              is.numeric(cfg$lo),scalar(cfg$lo),is.numeric(cfg$hi),scalar(cfg$hi),
              cfg$lo>=1,cfg$hi<=max(chr_sizes),cfg$lo<=cfg$hi,cfg$lo%%1==0,cfg$hi%%1==0,
              is.numeric(cfg$depth),scalar(cfg$depth),between(cfg$depth,0,900),
              is.numeric(cfg$vaf),length(cfg$vaf)==2,all(between(cfg$vaf,0,100)),diff(cfg$vaf)>=0,
              is.character(cfg$query),scalar(cfg$query),is.logical(cfg$onlyHits),scalar(cfg$onlyHits))
    for (key in names(allowed)) stopifnot(is.character(cfg[[key]]),scalar(cfg[[key]]),cfg[[key]] %in% allowed[[key]])
    for (key in names(allowed)) updateSelectInput(session,key,selected=cfg[[key]])
    for (key in c("depth","vaf")) updateSliderInput(session,key,value=cfg[[key]])
    for (key in c("lo","hi")) updateNumericInput(session,key,value=cfg[[key]])
    updateTextInput(session,"query",value=cfg$query)
    updateCheckboxInput(session,"onlyHits",value=cfg$onlyHits)
    showNotification("Arama ayarları yüklendi.")
  },error=function(e) showNotification("Geçersiz ayar dosyası.",type="error"))
})
