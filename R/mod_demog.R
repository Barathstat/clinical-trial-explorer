# R/mod_demog.R
# Demographics: one clean, full-width Table 1

demog_ui <- function(id) {
  ns <- NS(id)
  card(
    full_screen = TRUE,
    card_header(
      class = "d-flex justify-content-between align-items-center",
      div(
        h5("Demographics", class = "mb-0"),
        div(class = "text-muted small", textOutput(ns("subtitle")))
      ),
      radioButtons(ns("pop"), NULL, inline = TRUE,
                   choices = c("Randomized \u00b7 planned arm" = "rand",
                               "Safety \u00b7 actual arm"      = "saf"))
    ),
    gt_output(ns("table"))
  )
}

demog_server <- function(id, subjects) {
  moduleServer(id, function(input, output, session) {
    
    tbl_data <- reactive({
      d <- subjects()
      d <- if (input$pop == "rand") {
        d %>% filter(RANDFL == "Y") %>% mutate(ARM = TRT01P)
      } else {
        d %>% filter(SAFFL == "Y") %>% mutate(ARM = TRT01A)
      }
      d %>%
        mutate(ARM  = droplevels(factor(ARM, levels = ARMS)),
               RACE = tools::toTitleCase(tolower(RACE)))
    })
    
    output$subtitle <- renderText({
      pop <- if (input$pop == "rand") {
        "Randomized population \u00b7 planned treatment"
      } else {
        "Safety population \u00b7 actual treatment"
      }
      sprintf("%s \u00b7 N = %d", pop, nrow(tbl_data()))
    })
    
    output$table <- render_gt({
      validate(need(nrow(tbl_data()) > 0, "No subjects match the current filters."))
      tbl_data() %>%
        mutate(
          AGEGR1 = factor(AGEGR1, levels = c("<65", "65-80", ">80")),
          SEX    = factor(SEX, levels = c("F", "M"), labels = c("Female", "Male"))
        ) %>%
        select(ARM, AGE, AGEGR1, SEX, RACE) %>%
        tbl_summary(
          by        = ARM,
          label     = list(AGE ~ "Age (years)", AGEGR1 ~ "Age group",
                           SEX ~ "Sex", RACE ~ "Race"),
          type      = AGE ~ "continuous2",
          statistic = AGE ~ c("{mean} ({sd})", "{median} ({p25}, {p75})", "{min}, {max}"),
          missing   = "no"
        ) %>%
        add_overall(last = TRUE) %>%
        modify_header(label ~ "") %>%
        bold_labels() %>%
        as_gt() %>%
        tab_options(
          table.width               = gt::pct(100),
          table.font.size           = px(16),
          column_labels.font.weight = "bold",
          data_row.padding          = px(8)
        ) %>%
        opt_row_striping()
    })
  })
}