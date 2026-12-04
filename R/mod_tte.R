# R/mod_tte.R
# KM, statistics, subgroup forest plot

tte_ui <- function(id) {
  ns <- NS(id)
  navset_card_underline(
    title = "Time to first dermatologic event: safety population, actual treatment",
    full_screen = TRUE,
    
    nav_panel(
      "Kaplan-Meier",
      layout_columns(
        col_widths = c(3, 3),
        input_switch(ns("risk"), "Number at risk", value = TRUE),
        input_switch(ns("ci"),   "95% confidence bands", value = FALSE)
      ),
      plotOutput(ns("km"), height = "620px")
    ),
    
    nav_panel(
      "Statistics",
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("Median time to event"), gt_output(ns("median"))),
        card(card_header("Cox model: hazard ratio vs placebo"), gt_output(ns("cox")))
      ),
      card(
        card_header("Proportional hazards check (Schoenfeld residuals)"),
        gt_output(ns("ph")),
        card_footer("p > 0.05: no evidence that the proportional hazards assumption is violated.")
      )
    ),
    
    nav_panel(
      "Subgroups",
      radioButtons(ns("subgroup"), NULL,
                   choices = c("By sex" = "SEX", "By age group" = "AGEGR1"),
                   inline = TRUE),
      plotOutput(ns("forest"), height = "520px"),
      p(class = "text-muted small",
        "Subgroup results are exploratory: small subgroups give wide intervals.")
    )
  )
}

tte_server <- function(id, subjects, adtte) {
  moduleServer(id, function(input, output, session) {
    
    tte <- reactive({
      adtte %>%
        filter(USUBJID %in% subjects()$USUBJID) %>%
        mutate(TRT01A = droplevels(factor(TRT01A, levels = ARMS)))
    })
    
    has_events <- reactive(nrow(tte()) > 0 && sum(tte()$CNSR == 0) > 0)
    can_model  <- reactive(has_events() && nlevels(tte()$TRT01A) > 1)
    no_data    <- "No subjects or events for the current filters."
    
    # ---- KM plot ----
    output$km <- renderPlot({
      validate(need(has_events(), no_data))
      
      p <- survfit2(Surv(AVAL, 1 - CNSR) ~ TRT01A, data = tte()) %>%
        ggsurvfit(linewidth = 1.1) +
        add_censor_mark(size = 2)
      
      if (input$ci) p <- p + add_confidence_interval()
      
      p <- p +
        scale_color_manual(values = ARM_COLORS) +
        scale_fill_manual(values = ARM_COLORS) +
        scale_ggsurvfit() +
        labs(x = "Days since first dose",
             y = "Without dermatologic event") +
        theme(text = element_text(size = 15),
              legend.position = "top",
              legend.text = element_text(size = 14))
      
      if (can_model()) p <- p + add_pvalue()
      
      if (input$risk) {
        p <- p + add_risktable(
          risktable_stats  = "n.risk",
          risktable_height = 0.22,
          size  = 4.5,
          theme = theme_risktable_default(axis.text.y.size = 13,
                                          plot.title.size  = 13)
        )
      }
      p
    }, res = 96)
    
    # ---- Median table ----
    output$median <- render_gt({
      validate(need(nrow(tte()) > 0, no_data))
      gt(make_median_table(tte())) %>%
        tab_source_note("NR = not reached (fewer than 50% had an event).")
    })
    
    # ---- Cox model ----
    output$cox <- render_gt({
      validate(need(can_model(), "Need at least two arms with events."))
      coxph(Surv(AVAL, 1 - CNSR) ~ TRT01A, data = tte()) %>%
        tbl_regression(exponentiate = TRUE, label = TRT01A ~ "Treatment") %>%
        as_gt()
    })
    
    # ---- PH check ----
    output$ph <- render_gt({
      validate(need(can_model(), "Need at least two arms with events."))
      z <- cox.zph(coxph(Surv(AVAL, 1 - CNSR) ~ TRT01A, data = tte()))$table
      tibble(Term = rownames(z),
             `Chi-square` = round(z[, "chisq"], 2),
             df = z[, "df"],
             p  = signif(z[, "p"], 2)) %>%
        gt()
    })
    
    # ---- Forest plot ----
    output$forest <- renderPlot({
      validate(need(can_model(), no_data))
      fd <- make_forest_data(tte(), input$subgroup)
      validate(need(nrow(fd) > 0, "Not enough data to estimate hazard ratios."))
      
      fd %>%
        mutate(group = factor(group, levels = rev(unique(group))),
               term  = factor(term, levels = ARMS[-1])) %>%
        ggplot(aes(x = hr, y = group, colour = term)) +
        geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
        geom_pointrange(aes(xmin = lcl, xmax = ucl),
                        position = position_dodge(width = 0.5),
                        size = 0.8, linewidth = 1) +
        scale_colour_manual(values = ARM_COLORS[-1]) +
        scale_x_log10() +
        labs(x = "Hazard ratio vs placebo (log scale)", y = NULL, colour = NULL) +
        theme_minimal(base_size = 15) +
        theme(legend.position = "top",
              panel.grid.minor = element_blank())
    }, res = 96)
  })
}