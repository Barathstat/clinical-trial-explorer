# R/mod_safety.R
# TEAE summary (click a row) -> AE listing

safety_ui <- function(id) {
  ns <- NS(id)
  tagList(
    card(
      full_screen = TRUE,
      card_header(
        class = "d-flex justify-content-between align-items-center flex-wrap gap-3",
        div(
          h5("Treatment-emergent adverse events", class = "mb-0"),
          div(class = "text-muted small",
              "Safety population \u00b7 actual treatment \u00b7 subjects counted once per term")
        ),
        div(
          class = "d-flex align-items-center gap-4",
          radioButtons(ns("min_pct"), "Preferred terms", inline = TRUE,
                       choices = c("All" = "0", "\u22655%" = "5",
                                   "\u226510%" = "10", "\u226520%" = "20"),
                       selected = "5"),
          input_switch(ns("serious"), "Serious only", value = FALSE)
        )
      ),
      DTOutput(ns("summary")),
      card_footer(class = "text-muted small",
                  "Click a row to list its adverse events below. Click again to clear.")
    ),
    card(
      card_header(textOutput(ns("listing_title"))),
      DTOutput(ns("listing"))
    )
  )
}

safety_server <- function(id, subjects, adae) {
  moduleServer(id, function(input, output, session) {
    
    saf <- reactive(filter(subjects(), SAFFL == "Y"))
    
    teae <- reactive({
      d <- adae %>% filter(TRTEMFL == "Y", USUBJID %in% saf()$USUBJID)
      if (input$serious) d <- filter(d, AESER == "Y")
      d
    })
    
    summary_tbl <- reactive(make_teae_summary(saf(), teae(), as.numeric(input$min_pct)))
    
    # ---- Summary table ----
    output$summary <- renderDT({
      validate(
        need(nrow(saf()) > 0,  "No subjects match the current filters."),
        need(nrow(teae()) > 0, "No adverse events for the current selection.")
      )
      tbl   <- summary_tbl()
      denom <- count(saf(), TRT01A)
      arms  <- intersect(ARMS, names(tbl))
      n_lab <- denom$n[match(arms, denom$TRT01A)]
      
      datatable(
        tbl,
        selection = "single",
        rownames  = FALSE,
        style     = "bootstrap5",
        class     = "table table-sm table-hover",
        colnames  = c("level", "AEBODSYS", "AEDECOD", "",
                      paste0(arms, " (N=", n_lab, ")")),
        options   = list(
          dom = "t", paging = FALSE, ordering = FALSE,
          scrollY = "480px", scrollCollapse = TRUE,
          columnDefs = list(
            list(visible = FALSE, targets = 0:2),
            list(className = "dt-center", targets = 4:(ncol(tbl) - 1))
          )
        )
      ) %>%
        formatStyle("level", target = "row",
                    fontWeight      = styleEqual(c(0, 1), c("bold", "bold")),
                    backgroundColor = styleEqual(c(0, 1), c("#E8EEF5", "#F5F5F5")))
    })
    
    # ---- Selected row -> listing ----
    selected_row <- reactive({
      sel <- input$summary_rows_selected
      if (length(sel) == 1) summary_tbl()[sel, ] else NULL
    })
    
    listing <- reactive({
      row <- selected_row()
      req(row)
      d <- teae()
      if (row$level == 1) d <- filter(d, AEBODSYS == row$AEBODSYS)
      if (row$level == 2) d <- filter(d, AEBODSYS == row$AEBODSYS, AEDECOD == row$AEDECOD)
      d %>%
        arrange(USUBJID, ASTDY) %>%
        transmute(
          Subject           = USUBJID,
          Arm               = TRT01A,
          `Preferred term`  = title_case(AEDECOD),
          `Start day`       = ASTDY,
          `Duration (days)` = ADURN,
          Severity          = title_case(ASEV),
          Serious           = if_else(AESER == "Y", "Yes", "No"),
          Related           = title_case(AEREL)
        )
    })
    
    output$listing_title <- renderText({
      row <- selected_row()
      if (is.null(row)) return("AE listing")
      d <- listing()
      sprintf("AE listing: %s \u00b7 %d events in %d subjects",
              trimws(row$Term), nrow(d), n_distinct(d$Subject))
    })
    
    output$listing <- renderDT({
      validate(need(!is.null(selected_row()),
                    "Select a row in the table above to see the individual adverse events."))
      datatable(
        listing(),
        rownames = FALSE,
        style    = "bootstrap5",
        class    = "table table-sm table-hover",
        options  = list(
          dom = "tp", pageLength = 10, scrollX = TRUE,
          columnDefs = list(list(className = "dt-center", targets = 3:7))
        )
      )
    })
  })
}