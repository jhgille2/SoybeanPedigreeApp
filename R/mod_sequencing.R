##################################################
## Sequencing data card for the line passport
##
## Shows which genome assemblies, long reads, short reads and SNP
## genotyping exist for the selected line, or for every line in the
## pedigree on screen, with links to each record and a CSV download.
## Data come from data/sequencing.csv (see data-raw/build_sequencing.R).
##################################################

mod_sequencing_ui <- function(id) {
  ns <- NS(id)
  card(
    full_screen = TRUE,
    card_header(
      class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
      "Sequencing data",
      div(
        class = "d-flex align-items-center gap-3",
        tags$style(HTML(".seq-scope .radio-inline { margin-right: 1rem; } .seq-scope .form-group { margin-bottom: 0; }")),
        div(class = "seq-scope", radioButtons(ns("scope"), NULL, inline = TRUE,
                     choices = c("This line" = "line", "Every line in this pedigree" = "pedigree"))),
        downloadButton(ns("download"), "Download CSV", class = "btn-sm")
      )
    ),
    uiOutput(ns("summary")),
    DTOutput(ns("table")),
    tags$p(class = "small text-muted mt-2",
           "Records are matched to lines by name, synonym and PI number, so check the",
           "\"Matched on\" column before relying on one. Sources: genome assemblies and",
           "resequencing/genotyping panels in the",
           tags$a("SoyBase Data Store", href = soybase_datastore, target = "_blank"),
           "and runs and assemblies in NCBI SRA/Assembly (via ENA). Links for reads open",
           "NCBI SRA filtered to the BioSample.")
  )
}

# `line` is a reactive with the selected line; `pedigree_lines` a reactive
# with the named lines in the current pedigree view.
mod_sequencing_server <- function(id, d, line, pedigree_lines) {
  moduleServer(id, function(input, output, session) {
    ids <- reactive({
      if (identical(input$scope, "pedigree")) pedigree_lines() else line()
    })

    records <- reactive({
      d$sequencing[d$sequencing$line %in% ids(), ]
    })

    output$summary <- renderUI({
      s <- sequencing_summary(d$sequencing, ids())
      many <- length(ids()) > 1
      badges <- pmap(s, function(category, label, n, lines) {
        has <- n > 0
        txt <- if (!has) "none found"
               else if (many) sprintf("%d of %d lines", lines, length(ids()))
               else sprintf("%d record%s", n, if (n == 1) "" else "s")
        span(class = paste("badge rounded-pill me-2 mb-2 p-2",
                           if (has) "text-bg-success" else "text-bg-light border"),
             HTML(if (has) "&#10003; " else "&ndash; "), paste0(label, ": ", txt))
      })
      div(class = "mb-2", badges)
    })

    output$table <- renderDT({
      r <- records()
      shown <- tibble(
        Line = r$line,
        Data = unname(sequencing_categories[r$category]),
        Source = r$source,
        Details = r$detail,
        Link = sprintf('<a href="%s" target="_blank">%s</a>',
                       htmltools::htmlEscape(r$url), htmltools::htmlEscape(r$accession)),
        `Matched on` = r$matched_on
      )
      if (!identical(input$scope, "pedigree")) shown$Line <- NULL
      datatable(shown, escape = FALSE, rownames = FALSE, selection = "none",
                filter = "top",
                options = list(pageLength = 10, scrollX = TRUE,
                               language = list(emptyTable = "No sequencing records found for these lines.")))
    })

    output$download <- downloadHandler(
      filename = function() {
        paste0("sequencing_", make.names(line()),
               if (identical(input$scope, "pedigree")) "_pedigree" else "", ".csv")
      },
      content = function(file) readr::write_csv(records(), file, na = "")
    )
  })
}
