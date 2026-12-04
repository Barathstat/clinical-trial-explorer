# R/fn_safety.R
# TEAE summary by SOC / PT: subjects counted once per level

make_teae_summary <- function(saf, teae, min_pct = 0) {
  denom <- saf %>% count(TRT01A, name = "N")
  
  any <- teae %>% distinct(USUBJID, TRT01A) %>% count(TRT01A) %>%
    mutate(AEBODSYS = "Any TEAE", AEDECOD = "", level = 0)
  soc <- teae %>% distinct(USUBJID, TRT01A, AEBODSYS) %>%
    count(TRT01A, AEBODSYS) %>% mutate(AEDECOD = "", level = 1)
  pt  <- teae %>% distinct(USUBJID, TRT01A, AEBODSYS, AEDECOD) %>%
    count(TRT01A, AEBODSYS, AEDECOD) %>% mutate(level = 2)
  
  # Keep PTs reaching min_pct in at least one arm, and their SOCs
  pt <- pt %>%
    left_join(denom, by = "TRT01A") %>%
    group_by(AEBODSYS, AEDECOD) %>%
    filter(any(100 * n / N >= min_pct)) %>%
    ungroup() %>% select(-N)
  soc <- soc %>% filter(AEBODSYS %in% pt$AEBODSYS)
  
  soc_order <- soc %>% group_by(AEBODSYS) %>% summarise(tot = sum(n))
  pt_order  <- pt %>% group_by(AEBODSYS, AEDECOD) %>%
    summarise(pt_tot = sum(n), .groups = "drop")
  
  bind_rows(any, soc, pt) %>%
    left_join(denom, by = "TRT01A") %>%
    mutate(value = sprintf("%d (%.1f%%)", n, 100 * n / N)) %>%
    select(level, AEBODSYS, AEDECOD, TRT01A, value) %>%
    pivot_wider(names_from = TRT01A, values_from = value, values_fill = "0") %>%
    left_join(soc_order, by = "AEBODSYS") %>%
    left_join(pt_order, by = c("AEBODSYS", "AEDECOD")) %>%
    arrange(level > 0, desc(tot), AEBODSYS, level, desc(pt_tot)) %>%
    mutate(Term = case_when(
      level == 0 ~ AEBODSYS,
      level == 1 ~ title_case(AEBODSYS),
      TRUE       ~ paste0("\u00a0\u00a0\u00a0\u00a0", title_case(AEDECOD))
    )) %>%
    select(level, AEBODSYS, AEDECOD, Term, any_of(ARMS))
}