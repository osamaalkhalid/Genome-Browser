library(shiny)

make_table <- function(headers, rows) {
  tags$table(class = "table",
    tags$thead(tags$tr(lapply(headers, tags$th))),
    tags$tbody(lapply(rows, function(row) tags$tr(lapply(row, tags$td)))))
}
research_server <- function(input, output, session, identity, call_store) {
  allow_export <- function() req(isTRUE(call_store("export")$ok))
  # Check again when the download is requested, including previously issued URLs.
  csv_download <- function(name, data) downloadHandler(
    filename = function() paste0("PACA-AU_", name, ".csv"),
    content = function(file) {
      allow_export()
      write.csv(data(),file,row.names=FALSE,fileEncoding="UTF-8")
    })
  dataset <- reactive(sql_dataset(req(input$mode),req(input$method)))
  current <- reactive(subset_donor(dataset()$events, req(input$scope)))
  annotations <- reactive(subset_donor(dataset()$v, req(input$scope)))
  hits <- reactive(subset_donor(dataset()$matches, req(input$scope)))
  output$metrics <- renderUI({
    values <- c(n_distinct(current()$donor), nrow(current()), nrow(annotations()), nrow(hits()))
    labels <- c("Donör", "Benzersiz mutasyon", "Anotasyon kaydı", "ClinVar eşleşmesi")
    icons <- c("users", "dna", "layer-group", "book")
    div(class = "metrics", lapply(1:4, function(i)
      div(class = "box metric", icon(icons[i]), div(tags$span(labels[i]), strong(fmt(values[i]))))))
  })
  output$bars <- renderUI({
    counts <- as.numeric(table(factor(current()$chr, levels = chroms)))
    step <- ceiling(max(counts) / 4 / 25) * 25
    div(class = "bars",
      lapply(0:4, function(i) div(class = "tick", style = sprintf("bottom:%d%%", i*25), fmt(i*step))),
      lapply(seq_along(chroms), function(i) {
        label <- paste("Kromozom", chroms[i], "·", counts[i], "mutasyon")
        tags$button(class = "bar", title = label, 'aria-label' = label,
          onclick = sprintf("Shiny.setInputValue('bar','%s',{priority:'event'})", chroms[i]),
          tags$span(style = sprintf("height:%.2f%%", 25 * counts[i]/step)), tags$b(chroms[i]))
      }))
  })
  output$ring <- renderUI({
    counts <- as.numeric(table(factor(current()$type, levels = types)))
    pct <- counts * 100 / sum(counts)
    div(class = "distribution",
      div(class = "donut", style = sprintf("background:conic-gradient(#087f83 %.3f%%,#6372cc 0 %.3f%%,#eda343 0)", pct[1], sum(pct[1:2])),
          div(strong(fmt(sum(counts))), "Mutasyon")),
      div(class = "legend", lapply(1:3, function(i)
        div(tags$i(), names(types)[i], strong(fmt(counts[i])), tags$span(sprintf("%.1f%%", pct[i]))))))
  })
  output$comparison <- renderUI({
    make_table(c("Donör", "Mutasyon", "Anotasyon", "Kopya sayısı segmenti", "Yapısal bağlantı¹", "ClinVar"),
      lapply(donor_ids, function(key) {
        link <- tags$button(class = if (input$scope == key) "pick active" else "pick",
          onclick = sprintf("Shiny.setInputValue('pick','%s',{priority:'event'})", key), key)
        c(list(link), lapply(list(dataset()$events, dataset()$v, cnv, links, dataset()$matches),
                            function(x) fmt(sum(x$donor == key))))
      })) %>% tagList(p("¹ Kromozomlar arası veya aynı kromozomda 1 Mb üzerindeki bağlantılar."))
  })
  observeEvent(input$pick, updateSelectInput(session, "scope", selected = input$pick))
  map_key <- reactive(if (req(input$scope) == "*") "DO49184" else input$scope)
  map_data <- reactive({
    subset_donor(dataset()$v, map_key()) %>% filter(effect %in% input$effects) %>%
      group_by(id, chr, pos, ref, alt, symbol, gene, type, hit) %>%
      summarise(tx = paste(unique(transcript), collapse = ", "),
                effects = paste(unique(effect), collapse = ", "), .groups = "drop")
  })
  output$mapTitle <- renderText(paste(map_key(), " · ", fmt(nrow(map_data())), "mutasyon-gen çifti"))
  observe({
    req(input$page == "map", input$focus, input$zoom)
    payload <- list(names = chroms, sizes = chr_sizes, focus = input$focus, zoom = input$zoom,
                    layers = as.list(input$layers), points = map_data(), segments = subset_donor(cnv, map_key()),
                    links = subset_donor(links, map_key()))
    session$sendCustomMessage("circos", jsonlite::toJSON(payload, auto_unbox = TRUE, dataframe = "rows") |> as.character())
  })
  observeEvent(input$focusClick, updateSelectInput(session, "focus", selected = input$focusClick))
  observeEvent(input$restore, {
    updateSelectInput(session, "focus", selected = "*")
    updateCheckboxGroupInput(session, "layers", selected = c("cn","sv","snv"))
    updateSliderInput(session, "zoom", value = 5)
    updateSelectizeInput(session, "effects", selected = defaults)
  })
  clear <- function(chr = "*", query = "") {
    updateNumericInput(session,"lo",value=1)
    updateNumericInput(session,"hi",value=max(chr_sizes))
    updateSliderInput(session, "depth", value = 0)
    updateSliderInput(session, "vaf", value = c(0,100))
    updateSelectInput(session, "sample", selected = "*")
    updateTextInput(session, "query", value = query)
    updateSelectInput(session, "chr", selected = chr)
    for (field in c("effect", "kind")) updateSelectInput(session, field, selected = "*")
    updateCheckboxInput(session, "onlyHits", value = FALSE)
  }
  observeEvent(input$bar, {
    clear(input$bar)
    updateTabsetPanel(session, "page", selected = "records")
  })
  observeEvent(input$inspect, {
    updateSelectInput(session, "scope", selected = map_key())
    if (isTruthy(input$point)) clear(query = input$point) else clear(input$focus)
    updateTabsetPanel(session, "page", selected = "records")
  })
  observeEvent(input$reset, clear())
  filtered <- reactive({
    validate(need(isTRUE(input$lo>=1 && input$hi<=max(chr_sizes) && input$lo<=input$hi &&
                         input$lo%%1==0 && input$hi%%1==0),"Geçerli bir koordinat aralığı girin."))
    req(input$mode,input$method,input$depth,input$vaf)
    sql_search(input)
  })
  page <- reactiveVal(1L)
  pages <- reactive(max(1, ceiling(nrow(filtered())/12)))
  observeEvent(filtered(), page(1L), priority = 10)
  observeEvent(input$prev, page(max(1, page()-1)))
  observeEvent(input$nextPage, page(min(pages(), page()+1)))
  output$position <- renderText(paste(page(), "/", pages()))
  output$count <- renderText({
    v <- filtered()
    paste(fmt(nrow(v)), "kayıt ·", fmt(nrow(distinct(v, donor, id))), "mutasyon")
  })
  output$rows <- renderTable({
    validate(need(nrow(filtered()) > 0, "Kayıt bulunamadı. Filtreleri değiştirin."))
    filtered() %>% slice((page()-1)*12 + seq_len(12)) %>%
      transmute(Donör = donor, Örnek = sample_id, Mutasyon = id, Gen = symbol, Kromozom = chr,
                Başlangıç = fmt(pos), Alel = paste(ref, "→", alt), Protein = protein, Derinlik = depth, VAF = sprintf("%.1f%%",100*vaf), Sonuç = effect,
                Transkript = transcript, ClinVar = ifelse(hit, "Var", "—"))
  }, striped = FALSE, hover = TRUE)
  output$variantsCsv <- csv_download("varyantlar", filtered)
  selected_hits <- reactive({
    if (req(input$symbol) == "*") hits() else filter(hits(), hgnc_symbol == input$symbol)
  })
  output$clinicalCount <- renderText({
    v <- selected_hits()
    paste(nrow(v), "eşleşme ·", n_distinct(v$variant_id), "farklı ClinVar varyantı")
  })
  output$matches <- renderUI({
    v <- selected_hits()
    validate(need(nrow(v) > 0, "Bu seçim için eşleşme bulunamadı."))
    make_table(c("Donör", "Gen", "Konum", "Alel", "Klinik sınıflandırma", "İnceleme durumu", "ClinVar"),
      lapply(seq_len(nrow(v)), function(i) {
        r <- v[i, ]
        list(r$donor, strong(r$hgnc_symbol), paste0(r$chr, ":", r$pos), paste(r$ref, "→", r$alt),
             gsub(";", " · ", r$clinical_significance), r$review_status,
             tags$a(href = paste0("https://www.ncbi.nlm.nih.gov/clinvar/variation/", r$variant_id, "/"),
                    target = "_blank", rel = "noopener", r$variant_id, "↗"))
      }))
  })
  output$clinicalCsv <- csv_download("clinvar", selected_hits)
  source("analysis.R", local = TRUE, encoding = "UTF-8")
  source("compare.R",local=TRUE,encoding="UTF-8")
  source("workspace.R",local=TRUE,encoding="UTF-8")
}
server <- function(input,output,session) secure_server(input,output,session,research_server)
