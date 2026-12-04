
**Live app:** https://barath-raju.shinyapps.io/clinical-trial-explorer/

# Clinical Trial Explorer (R Shiny)

An interactive R Shiny app for exploring safety and time-to-event results from the public **CDISC pilot study (CDISCPILOT01)**, a randomized, placebo-controlled trial of xanomeline (low and high dose, transdermal patch) in Alzheimer's disease.

The app runs on the validated ADaM datasets (ADSL, ADAE, ADTTE) built in the companion project, [**cdisc-adam-pipeline**](https://github.com/Barathstat/cdisc-adam-pipeline). Together, the two projects cover the path from raw SDTM data to an interactive review tool.

---

## Features

**Global filters (sidebar):** sex, age group and race. Every tab updates instantly.

| Tab | What it shows |
|---|---|
| **Overview** | Randomized N, % completed, discontinuations due to AEs, % with any TEAE; end-of-study status by arm |
| **Demographics** | Table 1 with a switch between the randomized population (planned arm) and the safety population (actual arm) |
| **Safety** | TEAE summary by system organ class and preferred term (n, % of subjects), with a threshold (All / ≥5% / ≥10% / ≥20%) and a serious-only switch. **Click any row to drill down** to the individual AE records. |
| **Time to event** | Kaplan–Meier curves for time to first dermatologic event (number at risk, CI bands, log-rank p), median time to event, Cox hazard ratios vs placebo, proportional hazards check, and a subgroup forest plot |

---

## Statistical conventions

- **Populations:** demographics by planned treatment (randomized); safety and time to event by actual treatment (safety population). 12 subjects randomized to High Dose received Low Dose.
- **AE counting:** subjects are counted once per system organ class and preferred term. The denominator is the safety-population N per arm.
- **Time to event:** `Surv(AVAL, 1 - CNSR)`, because CDISC `CNSR = 1` means censored. Median shown as NR when not reached.
- **Subgroups:** hazard ratios per subgroup are exploratory. Subgroups that can't be modelled (no placebo subjects or no events) are skipped instead of erroring.

---

## Architecture

The app is built from **Shiny modules**: each tab is a self-contained UI + server pair. The filter module returns a reactive set of selected subjects, which every other module receives.

```mermaid
flowchart LR
    F[Filters module] -->|selected subjects| O[Overview]
    F --> D[Demographics]
    F --> S[Safety]
    F --> T[Time to event]
    ADSL[(ADSL)] --> F
    ADAE[(ADAE)] --> O & S
    ADTTE[(ADTTE)] --> T
```

```
clinical-trial-explorer/
├── app.R               # packages, data, page layout, module wiring
├── R/
│   ├── utils.R         # arm order, arm colours, helpers
│   ├── mod_filters.R   # sidebar filters -> reactive subjects
│   ├── mod_overview.R  # key numbers + disposition chart
│   ├── mod_demog.R     # Table 1
│   ├── fn_safety.R     # TEAE summary logic
│   ├── mod_safety.R    # TEAE table + drill-down listing
│   ├── fn_tte.R        # medians, Cox, forest-plot data
│   └── mod_tte.R       # KM, statistics, subgroups
├── data/               # ADaM datasets (from cdisc-adam-pipeline)
└── renv.lock           # locked package versions
```

---

## How to run

Requirements: R ≥ 4.1.

```r
renv::restore()   # install the exact package versions
shiny::runApp()   # launch the app
```

---

## Tech stack

`shiny` · `bslib` · `DT` · `gtsummary` · `gt` · `survival` · `ggsurvfit` · `ggplot2` · `dplyr` · `tidyr` · `renv`

## Author

**Barath U**, Data Scientist / Biostatistician
