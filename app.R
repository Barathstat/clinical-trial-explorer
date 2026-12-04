# app.R
# Clinical Trial Explorer: CDISCPILOT01

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DT)
library(gtsummary)
library(gt)
library(survival)
library(ggsurvfit)
library(broom.helpers)

# ---- Data (ADaM from the cdisc-adam-pipeline project) ----
adsl  <- readRDS("data/adsl.rds")
adae  <- readRDS("data/adae.rds")
adtte <- readRDS("data/adtte.rds")

# ---- UI ----
ui <- page_navbar(
  title   = "Clinical Trial Explorer: CDISCPILOT01",
  theme   = bs_theme(version = 5, bootswatch = "flatly"),
  sidebar = sidebar(filters_ui("filters", adsl), width = 260),
  nav_panel("Overview",      overview_ui("overview")),
  nav_panel("Demographics",  demog_ui("demog")),
  nav_panel("Safety",        safety_ui("safety")),
  nav_panel("Time to event", tte_ui("tte"))
)

# ---- Server ----
server <- function(input, output, session) {
  subjects <- filters_server("filters", adsl)
  overview_server("overview", subjects, adae)
  demog_server("demog", subjects)
  safety_server("safety", subjects, adae)
  tte_server("tte", subjects, adtte)
}

shinyApp(ui, server)