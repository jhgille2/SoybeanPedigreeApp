##################################################
## Pedigree module: graph, text pedigree, line details, descendants
##
## One or more lines can be selected. With several, their pedigrees are
## drawn together, lines found in more than one of them are highlighted,
## and a "How these lines are related" card gives their COP and shared
## ancestors.
##################################################

mod_pedigree_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 300,
      selectizeInput(ns("line"), "Lines", choices = NULL, multiple = TRUE,
                     options = list(placeholder = "Search by name, PI or synonym")),
      helpText("Add several lines to see their pedigrees together and how they are related."),
      sliderInput(ns("generations"), "Generations", min = 1, max = 20, value = 4),
      input_switch(ns("show_crosses"), "Show intermediate crosses", value = FALSE),
      conditionalPanel(
        sprintf("input['%s'] && input['%s'].length > 1", ns("line"), ns("line")),
        input_switch(ns("shared_only"), "Only show paths through shared ancestors", value = FALSE)
      ),
      helpText("Intermediate crosses are the unnamed F1 and backcross plants",
               "implied by the pedigree, e.g. Williams 82 = Williams*7/Kingwa",
               "has an F1 and six backcrosses to Williams."),
      helpText(HTML("Selected lines are <span style='background:#f4c95d;padding:0 3px'>gold</span>;",
                    "with several selected, lines in more than one of their pedigrees are",
                    "<span style='background:#e7a3d0;padding:0 3px'>pink</span>.")),
      helpText(HTML("With crosses shown, <span style='color:#b5487a'>pink</span> links come from the female parent,",
                    "<span style='color:#3c6e9f'>blue</span> from the male, and dashed links show a line selected from a cross.")),
      helpText("Hover over a line for its SoyBase notes and links.",
               "Double-click a line to re-centre on it."),
      downloadButton(ns("download"), "Download pedigree table", class = "btn-sm")
    ),
    card(
      full_screen = TRUE,
      min_height = "700px",
      card_header(textOutput(ns("graph_title"), inline = TRUE)),
      visNetworkOutput(ns("graph"), height = "650px")
    ),
    uiOutput(ns("relations_card")),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Text pedigree"),
        verbatimTextOutput(ns("text"))
      ),
      card(
        card_header(textOutput(ns("info_title"), inline = TRUE)),
        uiOutput(ns("info"))
      )
    ),
    navset_card_tab(
      nav_panel("Lines in this pedigree", DTOutput(ns("crosses"))),
      nav_panel(textOutput(ns("desc_title"), inline = TRUE), DTOutput(ns("descendants"))),
      nav_panel("GRIN traits", uiOutput(ns("traits")))
    )
  )
}

mod_pedigree_server <- function(id, d, default_line = "Williams 82", max_lines = 10) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    choose_lines <- function(x) {
      updateSelectizeInput(session, "line", choices = d$choices, selected = x,
                           server = TRUE,
                           options = list(searchField = c("label", "synonyms"),
                                          maxItems = max_lines))
    }

    # Start on ?line=... if given (several separated by commas), so a
    # view can be shared by link.
    observe({
      q <- query_lines(parseQueryString(session$clientData$url_search)$line, d$lines$id)
      choose_lines(if (length(q)) head(q, max_lines) else default_line)
    }) |> bindEvent(TRUE, once = TRUE)

    observeEvent(input$recentre, {
      if (isTRUE(d$ped$named[match(input$recentre, d$ped$id)])) choose_lines(input$recentre)
    })

    lines <- reactive({
      x <- intersect(input$line, d$lines$id)
      req(length(x) > 0)
      x
    }) |> debounce(300)

    multi <- reactive(length(lines()) > 1)
    lines_label <- reactive(paste_names(lines()))

    # Kinship of each selected line with everyone; kept for the session
    # so adding a line doesn't recompute the others.
    kin_cache <- new.env(parent = emptyenv())
    kin <- reactive({
      setNames(map(lines(), function(l) {
        if (is.null(kin_cache[[l]])) kin_cache[[l]] <- kinship_with(d$ped, l, d$graph)
        kin_cache[[l]]
      }), lines())
    })

    sets <- reactive(ancestry_sets(d$ped, lines(), d$graph))
    shared_ids <- reactive(shared_membership(sets()))
    shared <- reactive({
      req(multi())
      shared_ancestors(d$ped, lines(), d$graph, sets())
    })

    view <- reactive({
      sub <- ancestors(d$ped, lines(), input$generations)
      if (multi() && isTRUE(input$shared_only)) sub <- shared_paths(sub, lines(), names(shared_ids()))
      sub
    })

    crosses <- reactive({
      cross_table(view(), d$ped, d$lines, lines(), d$graph, kin = kin(), sets = sets())
    })

    output$graph_title <- renderText({
      n <- sum(view()$named)
      if (!multi()) {
        return(sprintf("Pedigree of %s: %d lines over %d generations", lines(), n, input$generations))
      }
      n_shared <- sum(names(shared_ids()) %in% view()$id[view()$named])
      sprintf("Pedigrees of %s: %d lines over %d generations, %d in more than one pedigree",
              lines_label(), n, input$generations, n_shared)
    })

    output$graph <- renderVisNetwork({
      net <- pedigree_network(view(), lines(), d$lines, collapse = !input$show_crosses,
                              shared = shared_ids())
      pedigree_vis(net, ns("recentre"), compact = input$show_crosses)
    })

    # ---- How the selected lines are related --------------------------

    output$relations_card <- renderUI({
      if (!multi()) return(NULL)
      card(
        full_screen = TRUE,
        fill = FALSE,
        card_header("How these lines are related"),
        uiOutput(ns("relations_summary")),
        tags$h6("Coefficient of parentage"),
        div(style = "max-width: 900px", DTOutput(ns("relations_cop"))),
        tags$h6(class = "mt-3", "Shared ancestors"),
        DTOutput(ns("shared_table")),
        div(downloadButton(ns("download_shared"), "Download shared ancestors", class = "btn-sm"))
      )
    })

    output$relations_summary <- renderUI({
      sh <- shared()
      if (!nrow(sh)) {
        return(tags$p("These lines have no named ancestors in common, so their COP is 0",
                      "(lines with no recorded parents are treated as unrelated)."))
      }
      near <- sh$ancestor[sh$nearest]
      tags$p(
        sprintf("%d named lines appear in more than one of these pedigrees.", nrow(sh)),
        "Where the pedigrees meet (the most recent shared lines): ",
        tags$b(paste_names(head(near, 8))),
        if (length(near) > 8) sprintf(" and %d more.", length(near) - 8) else "."
      )
    })

    output$relations_cop <- renderDT({
      m <- round(kinship_matrix(d$ped, lines(), d$graph), 4)
      df <- data.frame(line = rownames(m), m, check.names = FALSE)
      datatable(df, rownames = FALSE, selection = "none",
                options = list(dom = "t", ordering = FALSE, scrollX = TRUE, pageLength = max_lines)) |>
        formatStyle(colnames(m), background = cop_shading())
    })

    output$shared_table <- renderDT({
      sh <- shared()
      cop_cols <- grep("^COP with ", names(sh))
      sh$nearest <- if_else(sh$nearest, "Yes", "")
      datatable(sh, rownames = FALSE, selection = "none",
                colnames = c("Shared line", "Lines", "In the pedigree of", "Where pedigrees meet",
                             names(sh)[cop_cols]),
                options = list(pageLength = 8, scrollX = TRUE)) |>
        formatStyle(names(sh)[cop_cols], background = cop_shading())
    })

    output$download_shared <- downloadHandler(
      filename = function() "shared_ancestors.csv",
      content  = function(file) readr::write_csv(shared(), file, na = "")
    )

    # ---- Text pedigree and line details ------------------------------

    output$text <- renderText(pedigree_text(crosses()))

    output$info_title <- renderText(if (multi()) "About these lines" else "About this line")

    output$info <- renderUI({
      if (!multi()) return(line_info(lines(), d))
      panels <- map(lines(), ~ accordion_panel(.x, line_info(.x, d), value = .x))
      do.call(accordion, c(panels, list(open = lines()[1])))
    })

    output$crosses <- renderDT({
      tab <- crosses()
      cols <- if (multi()) {
        c("Line", "Pedigree", "SoyBase female", "SoyBase male", "In the pedigree of",
          grep("^COP with ", names(tab), value = TRUE))
      } else {
        c("Line", "Pedigree", "SoyBase female", "SoyBase male", paste("COP with", lines()))
      }
      datatable(tab, colnames = cols, rownames = FALSE, selection = "none",
                options = list(pageLength = 10, scrollX = TRUE))
    })

    desc <- reactive({
      if (multi()) descendant_table(d$ped, lines(), d$graph, kin())
      else descendants(d$ped, lines(), d$graph)
    })

    output$desc_title <- renderText(sprintf("Lines descended from %s (%d)",
                                            if (multi()) "these lines" else lines(), nrow(desc())))

    output$descendants <- renderDT({
      tab <- desc()
      cols <- if (multi()) {
        c("Line", "Descended from", "Number of selected lines", grep("^COP with ", names(tab), value = TRUE))
      } else {
        c("Line", paste("COP with", lines()))
      }
      datatable(tab, colnames = cols, rownames = FALSE, selection = "none",
                options = list(pageLength = 10, scrollX = TRUE))
    })

    output$traits <- renderUI({
      tr <- trait_comparison(d$traits, lines())
      if (is.null(tr)) {
        return(tags$p(if (multi()) "No GRIN evaluations for these lines" else "No GRIN evaluations for this line",
                      "(traits are joined by PI number from the 2021 GRIN export)."))
      }
      missing <- setdiff(lines(), names(tr))
      tagList(
        tags$table(
          class = "table table-sm",
          tags$thead(tags$tr(map(c(if (multi()) "Trait" else "", names(tr)[-1]), tags$th))),
          tags$tbody(pmap(tr, function(...) {
            v <- c(...)
            tags$tr(map(ifelse(is.na(v), "", v), tags$td))
          }))
        ),
        if (multi() && length(missing))
          tags$p(class = "text-muted", "No GRIN evaluations for ", paste_names(missing), ".")
      )
    })

    output$download <- downloadHandler(
      filename = function() paste0("pedigree_", paste(make.names(lines()), collapse = "_"), ".csv"),
      content  = function(file) readr::write_csv(crosses(), file, na = "")
    )
  })
}

# Details card for one line.
line_info <- function(line, d) {
  r <- d$lines[match(line, d$lines$id), ]
  p <- d$ped[match(line, d$ped$id), ]
  tagList(
    tags$p(tags$b("Pedigree: "), purdy_string(d$ped, line) %|na|% "no parents recorded (founder)"),
    if (!is.na(r$female) || !is.na(r$male))
      tags$p(tags$b("SoyBase parent fields: "), r$female %|na|% "-", " × ", r$male %|na|% "-"),
    if (isTRUE(p$repaired))
      tags$p(class = "text-warning",
             "SoyBase's pedigree string for this line is malformed and was repaired; check it against the source."),
    if (!is.na(r$pi_number)) tags$p(tags$b("PI: "), tags$a(r$pi_number, href = grin_url(r$pi_number), target = "_blank")),
    if (!is.na(r$synonyms)) tags$p(tags$b("Also known as: "), r$synonyms),
    if (!is.na(r$comments)) tags$p(tags$b("SoyBase notes: "), r$comments),
    tags$p(tags$a("Open the SoyBase parentage viewer", href = soybase_parentage_url, target = "_blank"))
  )
}

# "A", "A and B", "A, B and C"
paste_names <- function(x) {
  if (length(x) <= 1) return(paste(x))
  paste(paste(head(x, -1), collapse = ", "), "and", tail(x, 1))
}

cop_shading <- function() {
  styleInterval(c(0.05, 0.1, 0.2, 0.3, 0.5, 0.75),
                c("#ffffff", "#f3f6fa", "#e1eaf4", "#c7d8eb", "#a6c2df", "#7ea6cf", "#5a89bd"))
}

# Draw a pedigree_network() result. Double-clicking a node sends its
# id to `recentre_input`.
# `compact` packs levels closer, for the much taller graph with
# intermediate crosses shown.
pedigree_vis <- function(net, recentre_input, compact = FALSE) {
  visNetwork(net$nodes, net$edges) |>
    visGroups(groupname = "focal",   shape = "box", color = list(background = "#f4c95d", border = "#9a7b1c"),
              font = list(bold = TRUE)) |>
    visGroups(groupname = "shared",  shape = "box", color = list(background = "#e7a3d0", border = "#8e3b72"),
              borderWidth = 2) |>
    visGroups(groupname = "line",    shape = "box", color = list(background = "#d6e6f5", border = "#3c6e9f")) |>
    visGroups(groupname = "founder", shape = "box", color = list(background = "#e6f2df", border = "#4f7f3a")) |>
    visGroups(groupname = "cross",   shape = "dot", size = 8, color = list(background = "#bbbbbb", border = "#777777"),
              font = list(size = 11, color = "#555555")) |>
    visGroups(groupname = "unknown", shape = "dot", size = 8, color = list(background = "#ffffff", border = "#999999")) |>
    visEdges(arrows = "to", smooth = FALSE) |>
    visHierarchicalLayout(direction = "UD", sortMethod = "directed",
                          levelSeparation = if (compact) 55 else 110,
                          nodeSpacing = if (compact) 110 else 140) |>
    visOptions(highlightNearest = list(enabled = TRUE, degree = 1, hover = FALSE)) |>
    visInteraction(hover = TRUE, tooltipDelay = 150, navigationButtons = TRUE) |>
    visEvents(doubleClick = sprintf(
      "function(e) { if (e.nodes.length) Shiny.setInputValue('%s', e.nodes[0], {priority: 'event'}); }",
      recentre_input
    ))
}

`%|na|%` <- function(a, b) if (length(a) == 0 || is.na(a)) b else a
