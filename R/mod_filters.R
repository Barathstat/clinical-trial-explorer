# R/mod_filters.R
# Sidebar filters -> returns a reactive of the selected ADSL subjects

filters_ui <- function(id, adsl) {
  ns <- NS(id)
  tagList(
    h5("Filter subjects"),
    checkboxGroupInput(ns("sex"), "Sex",
                       choices = c("Female" = "F", "Male" = "M"),
                       selected = c("F", "M")),
    checkboxGroupInput(ns("agegr"), "Age group",
                       choices = c("<65", "65-80", ">80"),
                       selected = c("<65", "65-80", ">80")),
    checkboxGroupInput(ns("race"), "Race",
                       choices = sort(unique(adsl$RACE)),
                       selected = sort(unique(adsl$RACE))),
    actionButton(ns("reset"), "Reset filters",
                 class = "btn-outline-secondary btn-sm"),
    hr(),
    textOutput(ns("n_selected"))
  )
}

filters_server <- function(id, adsl) {
  moduleServer(id, function(input, output, session) {
    
    observeEvent(input$reset, {
      updateCheckboxGroupInput(session, "sex",   selected = c("F", "M"))
      updateCheckboxGroupInput(session, "agegr", selected = c("<65", "65-80", ">80"))
      updateCheckboxGroupInput(session, "race",  selected = sort(unique(adsl$RACE)))
    })
    
    selected <- reactive({
      adsl %>%
        filter(SEX    %in% input$sex,
               AGEGR1 %in% input$agegr,
               RACE   %in% input$race)
    })
    
    output$n_selected <- renderText({
      sprintf("%d of %d randomized subjects selected",
              sum(selected()$RANDFL == "Y"),
              sum(adsl$RANDFL == "Y"))
    })
    
    selected   # return the reactive itself (not selected())
  })
}