# R/utils.R
# Shared constants and helpers

ARMS <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")

pct <- function(x, n) {
  if (n == 0) return("-")
  sprintf("%.1f%%", 100 * x / n)
}

# One colour per arm, used in every plot
ARM_COLORS <- c(
  "Placebo"              = "#7F7F7F",
  "Xanomeline Low Dose"  = "#2C7FB8",
  "Xanomeline High Dose" = "#D95F0E"
)



# "APPLICATION SITE PRURITUS" -> "Application Site Pruritus"
title_case <- function(x) ifelse(is.na(x), NA_character_, tools::toTitleCase(tolower(x)))