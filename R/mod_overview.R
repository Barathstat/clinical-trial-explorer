# R/mod_overview.R
# Key numbers + end-of-study status by arm

overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    layout_column_wrap(
      width = 1/4,
      value_box("Randomized",         textOutput(ns("n_rand"))),
      value_box("Completed",          textOutput(ns("pct_comp"))),
      value_box("Stopped due to AE",  textOutput(ns("n_ae_disc"))),
      value_box("Any TEAE",           textOutput(ns("pct_teae")))
    ),
    card(
      card_header("End-of-study status by actual treatment (safety population)"),
      plotOutput(ns("dispo_plot"), height = 350)
    )
  )
}

overview_server <- function(id, subjects, adae) {
  moduleServer(id, function(input, output, session) {
    
    saf <- reactive(filter(subjects(), SAFFL == "Y"))
    
    output$n_rand <- renderText(sum(subjects()$RANDFL == "Y"))
    
    output$pct_comp <- renderText({
      s <- saf()
      pct(sum(s$EOSSTT == "COMPLETED"), nrow(s))
    })
    
    output$n_ae_disc <- renderText({
      sum(saf()$DCSREAS == "ADVERSE EVENT", na.rm = TRUE)
    })
    
    output$pct_teae <- renderText({
      s <- saf()
      n <- adae %>%
        filter(TRTEMFL == "Y", USUBJID %in% s$USUBJID) %>%
        distinct(USUBJID) %>% nrow()
      pct(n, nrow(s))
    })
    
    output$dispo_plot <- renderPlot({
      validate(need(nrow(saf()) > 0, "No subjects match the current filters."))
      saf() %>%
        mutate(
          status = case_when(
            EOSSTT == "COMPLETED"      ~ "Completed",
            DCSREAS == "ADVERSE EVENT" ~ "Discontinued: adverse event",
            TRUE                       ~ "Discontinued: other reason"
          ),
          status = factor(status, levels = c("Discontinued: other reason",
                                             "Discontinued: adverse event",
                                             "Completed")),
          TRT01A = factor(TRT01A, levels = rev(ARMS))
        ) %>%
        count(TRT01A, status) %>%
        ggplot(aes(x = n, y = TRT01A, fill = status)) +
        geom_col(width = 0.6) +
        scale_fill_manual(
          values = c("Completed"                   = "#4C9F70",
                     "Discontinued: adverse event" = "#D1495B",
                     "Discontinued: other reason"  = "#BDBDBD"),
          breaks = c("Completed", "Discontinued: adverse event",
                     "Discontinued: other reason")
        ) +
        labs(x = "Subjects", y = NULL, fill = NULL) +
        theme_minimal(base_size = 15) +
        theme(legend.position = "top",
              panel.grid.major.y = element_blank(),
              panel.grid.minor = element_blank())
    }, res = 96)
  })
}