# The purpose of this script is to compare mean concentrations of measured constituents across catchments over a common period of observation (TSC 32-145) within each year using generalized least square models (GLS) that accounted for temporal autocorrelation of daily observations
# 
# Input: Mean_daily file from 08_Catchment_Analysis script that is located in "Storms_clean_repo/Output_from_analysis/08_Catchment_characteristics/mean_daily.csv"
# 
# Step 1) import full file 
# Step 2) model without autocorrelation structure or transformations
# Step 3) Check model assumptions
# Step 4) Transform if needed (log/heterogeneous variances)
# Step 5) Add correlation structure- ususually ARMA needed to be used: 
#   
#   mod <- gls(dailyNO3 ~ site.ID, 
#              na.action = na.omit, 
#              data = mean_daily_xxxx, 
#              correlation = corARMA(form = ~ julian|site.ID, p = 1, q = 1))
#   
#   Step 6) Check ACF and PACF plots for autocorrelation 
# Step 7)*if necessary use AIC to determine which autocorrelation structure is most appropriate 
# Step 8) Post-hoc analysis - pairwise comparison if there is significance among site
# Step 9) plot box plots
# 
# This script also contains CVs of each constituent
# -Perform linear regression to compare CVs
# 
# Output: boxplots with letters signifying difference 


# ==============================================================================
# gls_models.R
# Author: Jake Cavaiani (refactored)
# Purpose: Compare mean daily constituent concentrations across catchments over
#          a common period (TSC 32-145) within each year using GLS models with
#          temporal autocorrelation structures. Produces a manuscript-ready
#          summary table of best-fit models. [1]
# ==============================================================================

# ==============================================================================
# gls_models.R
# Purpose: GLS models of daily constituent concentrations ~ site.ID, fit
#          separately by year over a per-year common observation window.
#          Model selection across corARMA(p,q) via AICc (ML); best model
#          refit with REML for reporting.
# ==============================================================================
rm(list=ls(all=TRUE))

# ---- 1. Libraries ------------------------------------------------------------
suppressPackageStartupMessages({
  library(here); library(tidyverse); library(nlme); library(AICcmodavg)
})

# ---- 2. Data -----------------------------------------------------------------
mean_daily <- read_csv(here("Output_from_analysis",
                            "08_Catchment_characteristics",
                            "mean_daily.csv")) %>%
  mutate(site.ID      = factor(site.ID),
         year         = lubridate::year(day),
         logDailyTurb = log(pmax(dailyTurb, 0.01)))

# ---- Common observation window ----------------------------------------------
date_ranges <- tibble(
  year = c(2015, 2018, 2019, 2020, 2021, 2022),
  start_date = as.Date(c("2015-06-26","2018-06-27","2019-06-16",
                         "2020-06-17","2021-06-12","2022-06-13")),
  end_date   = as.Date(c("2015-10-11","2018-10-12","2019-10-01",
                         "2020-09-30","2021-09-27","2022-09-28"))
)

mean_daily <- mean_daily %>%
  inner_join(date_ranges, by = "year") %>%
  filter(day >= start_date, day <= end_date) %>%
  select(-start_date, -end_date)

# ---- 3. Fit ARMA(p,q) suite (ML for selection, REML for reporting) ----------
fit_gls_suite <- function(response, data) {
  
  form <- as.formula(paste(response, "~ site.ID"))
  arma_grid <- list(c(1,1), c(1,2), c(2,1), c(2,2))
  
  fit_one <- function(pq, method = "ML") {
    tryCatch(
      gls(form, data = data, na.action = na.omit,
          correlation = corARMA(form = ~ julian | site.ID,
                                p = pq[1], q = pq[2]),
          method      = method),
      error = function(e) NULL)
  }
  
  mods <- setNames(lapply(arma_grid, fit_one, method = "ML"),
                   sprintf("ARMA(%d,%d)",
                           sapply(arma_grid, `[`, 1),
                           sapply(arma_grid, `[`, 2)))
  mods <- mods[!sapply(mods, is.null)]
  if (!length(mods)) return(NULL)
  
  aic_tab <- aictab(cand.set = mods, modnames = names(mods))
  best_nm <- as.character(aic_tab$Modnames[1])
  pq      <- as.integer(stringr::str_match(best_nm, "ARMA\\((\\d),(\\d)\\)")[, 2:3])
  best    <- fit_one(pq, method = "REML")
  if (is.null(best)) best <- mods[[best_nm]]
  
  list(best = best, best_name = best_nm, aic_table = aic_tab)
}

# ---- 4. Tidy summary row ----------------------------------------------------
model_summary_row <- function(constituent, year, res) {
  m  <- res$best
  an <- anova(m)
  tibble(
    constituent = constituent,
    year        = year,
    n           = nobs(m),
    best_struct = res$best_name,
    AICc        = AICcmodavg::AICc(m),
    logLik      = as.numeric(logLik(m)),
    F_site      = an$`F-value`[2],
    df_num      = an$numDF[2],
    df_den      = an$denDF[2],
    p_site      = an$`p-value`[2]
  )
}

# ---- 5. Constituents --------------------------------------------------------
constituents <- c("dailyNO3", "dailyfDOM", "logDailyTurb", "dailySPC")

# ---- Post-hoc: pairwise Tukey among catchments, only if omnibus p < alpha ---
posthoc_glht <- function(res, alpha = 0.05) {
  m  <- res$best
  an <- anova(m)
  p_omni <- an$`p-value`[2]
  if (is.na(p_omni) || p_omni >= alpha) return(NULL)
  if (nlevels(m$data$site.ID) < 2)      return(NULL)
  
  gh <- tryCatch(
    multcomp::glht(m, linfct = multcomp::mcp(site.ID = "Tukey")),
    error = function(e) NULL)
  if (is.null(gh)) return(NULL)
  
  s <- summary(gh, test = multcomp::adjusted("single-step"))  # family-wise
  ci <- confint(gh)$confint
  
  tibble(
    contrast  = names(s$test$coefficients),
    estimate  = as.numeric(s$test$coefficients),
    SE        = as.numeric(s$test$sigma),
    lwr       = ci[, "lwr"],
    upr       = ci[, "upr"],
    z         = as.numeric(s$test$tstat),
    p_adj     = as.numeric(s$test$pvalues)
  )
}

# ---- 6. Fit every constituent × year ----------------------------------------
grid <- tidyr::expand_grid(constituent = constituents,
                           year        = date_ranges$year)

results <- grid %>%
  mutate(
    data = map(year, ~filter(mean_daily, year == .x) %>%
                 mutate(site.ID = droplevels(site.ID))),
    fit  = map2(constituent, data, fit_gls_suite)
  ) %>%
  filter(!map_lgl(fit, is.null)) %>%
  mutate(
    summary  = pmap(list(constituent, year, fit), model_summary_row),
    posthoc  = map(fit, posthoc_glht)          # NULL if omnibus not significant
  )

# ---- 7. Manuscript summary table --------------------------------------------
summary_table <- bind_rows(results$summary) %>%
  mutate(across(c(AICc, logLik, F_site), ~round(.x, 2)),
         p_site = signif(p_site, 3)) %>%
  arrange(constituent, year)

print(summary_table, n = Inf)

out_dir <- here("Output_from_analysis", "10_gls_models", "20260913")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(summary_table, file.path(out_dir, "gls_summary_table.csv"))

# ---- 8. Full AIC tables per constituent-year (optional, for supplement) -----
aic_tables <- results %>%
  mutate(aic_df = map(fit, ~as_tibble(.x$aic_table))) %>%
  select(constituent, year, aic_df) %>%
  unnest(aic_df)

write_csv(aic_tables, file.path(out_dir, "gls_aic_tables.csv"))

# posthoc_table <- results %>%
#   filter(!map_lgl(posthoc, is.null)) %>%
#   select(constituent, year, posthoc) %>%
#   unnest(posthoc) %>%
#   mutate(across(c(estimate, SE, lwr, upr, z), ~round(.x, 3)),
#          p_adj = signif(p_adj, 3))
# 
# print(posthoc_table, n = Inf)
# write_csv(posthoc_table, file.path(out_dir, "gls_pairwise_tukey.csv"))

# ---- 9. Diagnostic: which combos failed to fit? -----------------------------
grid %>%
  mutate(data = map(year, ~filter(mean_daily, year == .x)),
         fit  = map2(constituent, data, fit_gls_suite),
         ok   = !map_lgl(fit, is.null)) %>%
  count(constituent, year, ok) %>%
  print(n = Inf)


# ---- 10. 1st paragraph for results section -----------------------------
summary_daily_mean <- mean_daily |> 
  group_by(site.ID) |> 
  summarize(mean_no3 = mean(dailyNO3, na.rm = TRUE),
            mean_fDOM = mean(dailyfDOM, na.rm = TRUE),
            mean_SPC = mean(dailySPC, na.rm = TRUE),
            mean_Turb = mean(dailyTurb, na.rm = TRUE))

daily_cols <- c(
  "dailyfDOM",
  "dailyNO3",
  "dailySPC",
  "dailyTurb",
  "dailyABS"
)

site_means <- mean_daily %>%
  dplyr::group_by(site.ID) %>%
  dplyr::summarise(
    dplyr::across(
      dplyr::all_of(daily_cols),
      ~ mean(.x, na.rm = TRUE),
      .names = "mean_{.col}"
    ),
    .groups = "drop"
  )

comparison_VAUL <- site_means %>%
  tidyr::pivot_longer(
    cols = dplyr::starts_with("mean_"),
    names_to = "variable",
    values_to = "mean_value"
  ) %>%
  dplyr::group_by(variable) %>%
  dplyr::summarise(
    non_vaul_mean = mean(mean_value[site.ID != "VAUL"], na.rm = TRUE),
    vaul_mean     = mean(mean_value[site.ID == "VAUL"], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    vaul_non_vaul_ratio = vaul_mean / non_vaul_mean
  )

comparison_MOOS <- site_means %>%
  tidyr::pivot_longer(
    cols = dplyr::starts_with("mean_"),
    names_to = "variable",
    values_to = "mean_value"
  ) %>%
  dplyr::group_by(variable) %>%
  dplyr::summarise(
    non_moos_mean = mean(mean_value[site.ID != "MOOS"], na.rm = TRUE),
    moos_mean     = mean(mean_value[site.ID == "MOOS"], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    moos_non_moos_ratio = moos_mean / non_moos_mean
  )

site_means_21_22 <- mean_daily %>%
  dplyr::filter(year %in% c(2021, 2022)) %>%
  dplyr::group_by(site.ID) %>%
  dplyr::summarise(
    dplyr::across(
      dplyr::all_of(daily_cols),
      ~ mean(.x, na.rm = TRUE),
      .names = "mean_{.col}"
    ),
    .groups = "drop"
  )

comparison_VAUL_21_22 <- site_means_21_22 %>%
  tidyr::pivot_longer(
    cols = dplyr::starts_with("mean_"),
    names_to = "variable",
    values_to = "mean_value"
  ) %>%
  dplyr::group_by(variable) %>%
  dplyr::summarise(
    non_vaul_mean = mean(
      mean_value[site.ID != "VAUL"],
      na.rm = TRUE
    ),
    vaul_mean = mean(
      mean_value[site.ID == "VAUL"],
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    vaul_non_vaul_ratio = vaul_mean / non_vaul_mean
  )


