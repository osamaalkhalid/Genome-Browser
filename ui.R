library(shiny)
fluidPage(
  title = "Genom Tarayıcısı | PACA-AU", lang = "tr",
  tags$head(tags$link(rel = "stylesheet", href = "styles.css"),
            tags$script(src = "ggcircos.js"), tags$script(src="english.js")),
  tags$header(div(class = "wrap mast",
    div(class = "brand", icon("dna"), div("Genom Tarayıcısı", tags$small("ICGC   /   PACA-AU"))),
    div(class = "university", div("Süleyman Demirel Üniversitesi", tags$small("Fen Bilimleri Enstitüsü")),
        tags$img(src = "sdu-logo.png", alt = "SDÜ")), tags$select(id="language", "aria-label"="Dil / Language", tags$option(value="tr","Türkçe"),tags$option(value="en","English")))),
  uiOutput("workspace")
)

