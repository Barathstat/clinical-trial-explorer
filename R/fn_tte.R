# R/fn_tte.R
# Time-to-event helpers (remember: Surv() needs 1 - CNSR)

nr <- function(x) ifelse(is.na(x), "NR", as.character(round(x, 1)))

# Median time to event per arm
make_median_table <- function(d) {
  d %>%
    group_by(TRT01A) %>%
    group_modify(~ {
      s <- summary(survfit(Surv(AVAL, 1 - CNSR) ~ 1, data = .x))$table
      tibble(N = s[["n.max"]], Events = s[["events"]],
             median = s[["median"]], lcl = s[["0.95LCL"]], ucl = s[["0.95UCL"]])
    }) %>%
    ungroup() %>%
    mutate(`Median (days)` = nr(median),
           `95% CI` = paste0(nr(lcl), ", ", nr(ucl))) %>%
    select(Arm = TRT01A, N, Events, `Median (days)`, `95% CI`)
}

# Hazard ratios vs placebo from a Cox model
cox_hr <- function(d) {
  d   <- mutate(d, TRT01A = droplevels(TRT01A))
  fit <- coxph(Surv(AVAL, 1 - CNSR) ~ TRT01A, data = d)
  ci  <- exp(confint(fit))
  tibble(term = sub("TRT01A", "", names(coef(fit))),
         hr = exp(coef(fit)), lcl = ci[, 1], ucl = ci[, 2])
}

# Returns no rows instead of an error when a subgroup can't be modelled
safe_cox <- function(d) {
  empty <- tibble(term = character(), hr = numeric(), lcl = numeric(), ucl = numeric())
  if (!"Placebo" %in% d$TRT01A || n_distinct(d$TRT01A) < 2 || sum(d$CNSR == 0) == 0) {
    return(empty)
  }
  tryCatch(suppressWarnings(cox_hr(d)), error = function(e) empty)
}

# Overall + per-level hazard ratios for one subgroup variable
make_forest_data <- function(d, var) {
  lv <- if (var == "AGEGR1") {
    intersect(c("<65", "65-80", ">80"), unique(d[[var]]))
  } else {
    sort(unique(d[[var]]))
  }
  
  by_level <- lapply(lv, function(l) {
    sub <- d[d[[var]] == l, ]
    safe_cox(sub) %>% mutate(group = paste0(l, " (n=", nrow(sub), ")"))
  })
  
  bind_rows(
    safe_cox(d) %>% mutate(group = paste0("Overall (n=", nrow(d), ")")),
    by_level
  ) %>%
    filter(is.finite(hr), is.finite(lcl), is.finite(ucl))
}