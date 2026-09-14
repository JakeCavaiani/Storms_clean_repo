# Antecedent Conditions Models
# =========================================================
# Antecedent Moisture Conditions - HI & Beta models
# =========================================================

# ---- Packages ----
suppressPackageStartupMessages({
  library(tidyverse); library(here); library(lme4); library(car)
  library(MuMIn); library(GGally); library(dotwhisker); library(rlang)
})

# ---- Read & prep data ----
AMC <- read.csv(here("Output_from_analysis", "compare_JSC_ATW_storm_totals",
                     "updated_AMC_HI_BETA_file_2509.csv")) |>
  mutate(date = as.Date(date, format = "%Y-%m-%d"),
         year = format(date, "%Y"))

zvars <- c("precip.week", "precip.month", "ThreeMonth", "Intensity", "TimeSinceChena")
AMC <- AMC |>
  mutate(across(all_of(zvars),
                ~as.numeric(scale(., center = TRUE, scale = TRUE)),
                .names = "{.col}_z"),
         TimeSinceChena_cent = as.numeric(scale(TimeSinceChena, TRUE, FALSE)),
         ln_HI   = log(Hyst_index  + 1),
         ln_beta = log(Beta_index  + 7))

# ---- Paths ----
plots_dir <- here("Output_from_analysis", "09_Antecedent_Conditions_models", "plots", "20260912")
coef_dir  <- here("Output_from_analysis", "09_Antecedent_Conditions_models", "plots", "20260912", "Coefficient_Plots")
dir.create(plots_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(coef_dir,  showWarnings = FALSE, recursive = TRUE)

# =========================================================
# Configuration: one row per site x response x metric
# 'filter_expr' & 'drop_precip_week' handle site-specific tweaks
# =========================================================
default_preds <- c("precip.week_z", "precip.month_z", "TimeSinceChena_z", "Intensity_z")

model_cfg <- tribble(
  ~metric, ~response_var, ~site.ID, ~filter_expr,           ~drop_precip_week,
  # HI - NO3
  "HI",   "NO3",  "MOOS", NA,                                FALSE,
  "HI",   "NO3",  "FRCH", NA,                                FALSE,
  "HI",   "NO3",  "POKE", NA,                                TRUE,
  "HI",   "NO3",  "CARI", NA,                                TRUE,
  "HI",   "NO3",  "STRT", NA,                                TRUE,
  "HI",   "NO3",  "VAUL", NA,                                FALSE,
  # HI - fDOM
  "HI",   "fDOM", "MOOS", NA,                                FALSE,
  "HI",   "fDOM", "FRCH", NA,                                FALSE,
  "HI",   "fDOM", "CARI", NA,                                TRUE,
  "HI",   "fDOM", "POKE", NA,                                TRUE,
  "HI",   "fDOM", "STRT", NA,                                FALSE,
  "HI",   "fDOM", "VAUL", NA,                                FALSE,
  # HI - SPC
  "HI",   "SPC",  "MOOS", NA,                                FALSE,
  "HI",   "SPC",  "FRCH", NA,                                FALSE,
  "HI",   "SPC",  "POKE", "ln_HI > 0",                       TRUE,
  "HI",   "SPC",  "CARI", NA,                                TRUE,
  "HI",   "SPC",  "STRT", NA,                                FALSE,
  "HI",   "SPC",  "VAUL", "ln_HI >= -0.5",                   FALSE,
  # HI - turb
  "HI",   "turb", "MOOS", NA,                                FALSE,
  "HI",   "turb", "FRCH", NA,                                FALSE,
  "HI",   "turb", "POKE", NA,                                FALSE,
  "HI",   "turb", "CARI", NA,                                TRUE,
  "HI",   "turb", "STRT", NA,                                FALSE,
  "HI",   "turb", "VAUL", NA,                                FALSE,
  # BETA - NO3
  "beta", "NO3",  "MOOS", NA,                                FALSE,
  "beta", "NO3",  "FRCH", NA,                                FALSE,
  "beta", "NO3",  "POKE", "ln_beta <= 2.4",                  TRUE,
  "beta", "NO3",  "CARI", "ln_beta >= 1.5",                  TRUE,
  "beta", "NO3",  "STRT", NA,                                TRUE,
  "beta", "NO3",  "VAUL", "ln_beta >= 1.6",                  FALSE,
  # BETA - fDOM
  "beta", "fDOM", "MOOS", NA,                                FALSE,
  "beta", "fDOM", "FRCH", "ln_beta >= 1.6",                  FALSE,
  "beta", "fDOM", "CARI", NA,                                TRUE,
  "beta", "fDOM", "POKE", NA,                                FALSE,
  "beta", "fDOM", "STRT", NA,                                FALSE,
  "beta", "fDOM", "VAUL", NA,                                FALSE,
  # BETA - SPC
  "beta", "SPC",  "MOOS", NA,                                FALSE,
  "beta", "SPC",  "FRCH", "ln_beta < 2",                     FALSE,
  "beta", "SPC",  "POKE", NA,                                FALSE,
  "beta", "SPC",  "CARI", "ln_beta > 0",                     TRUE,
  "beta", "SPC",  "STRT", "ln_beta < 2",                     FALSE,
  "beta", "SPC",  "VAUL", "ln_beta >= 1.6",                  FALSE,
  # BETA - turb
  "beta", "turb", "MOOS", NA,                                FALSE,
  "beta", "turb", "FRCH", NA,                                FALSE,
  "beta", "turb", "POKE", NA,                                FALSE,
  "beta", "turb", "CARI", NA,                                TRUE,
  "beta", "turb", "STRT", NA,                                FALSE,
  "beta", "turb", "VAUL", NA,                                FALSE
)

# =========================================================
# Helper functions
# =========================================================
subset_data <- function(metric, resp, site, filter_expr) {
  d <- AMC |> filter(response_var == resp, site.ID == site)
  if (!is.na(filter_expr)) d <- d |> filter(!!parse_expr(filter_expr))
  d
}

# Robust pairs plot: skips instead of erroring when ggpairs can't compute corrs
save_pairs <- function(dat, metric, resp, site) {
  yvar <- if (metric == "HI") "ln_HI" else "ln_beta"
  cols <- c("precip.week_z", "precip.month_z", "ThreeMonth_z",
            "Intensity_z", "TimeSinceChena_z", yvar)
  
  dplot <- dat |>
    dplyr::select(all_of(c(cols, "year"))) |>
    dplyr::filter(if_all(all_of(cols), is.finite))
  
  if (nrow(dplot) < 3) {
    message("  [pairs skipped: <3 finite rows] ", metric, " ", resp, " ", site)
    return(invisible(NULL))
  }
  
  p <- tryCatch(
    ggpairs(dplot, columns = cols,
            mapping = aes(color = as.factor(year))),
    error = function(e) {
      message("  [pairs skipped: ", conditionMessage(e), "] ",
              metric, " ", resp, " ", site)
      NULL
    }
  )
  if (is.null(p)) return(invisible(NULL))
  
  tryCatch(
    ggsave(file.path(plots_dir,
                     sprintf("%s_%s_%s_pairs.pdf", metric, resp, site)),
           p, width = 10, height = 10, units = "in"),
    error = function(e) message("  [ggsave failed: ", conditionMessage(e), "]")
  )
  invisible(p)
}

fit_amc_model <- function(metric, resp, site, filter_expr = NA, drop_precip_week = FALSE) {
  dat   <- subset_data(metric, resp, site, filter_expr)
  yvar  <- if (metric == "HI") "ln_HI" else "ln_beta"
  preds <- default_preds
  if (drop_precip_week) preds <- setdiff(preds, "precip.week_z")
  fml   <- reformulate(c(preds, "(1|year)"), response = yvar)
  
  save_pairs(dat, metric, resp, site)
  
  m <- tryCatch(lmer(fml, data = dat),
                error = function(e) {
                  message("lmer failed: ", metric, " ", resp, " ", site,
                          " -> ", conditionMessage(e))
                  NULL
                })
  if (is.null(m)) return(NULL)
  
  cat("\n========== ", metric, resp, site, " ==========\n")
  print(tryCatch(vif(m),          error = function(e) conditionMessage(e)))
  print(summary(m))
  print(tryCatch(confint(m),      error = function(e) conditionMessage(e)))
  print(tryCatch(r.squaredGLMM(m),error = function(e) conditionMessage(e)))
  m
}

# =========================================================
# Fit all models
# =========================================================
models <- model_cfg |>
  mutate(mod = pmap(list(metric, response_var, site.ID, filter_expr, drop_precip_week),
                    fit_amc_model))

get_mod <- function(metric_, resp_, site_) {
  models |> filter(metric == metric_, response_var == resp_, site.ID == site_) |>
    pull(mod) |> pluck(1)
}

# =========================================================
# Coefficient plot helper (shows both marginal & conditional R2)
# =========================================================
site_colors <- c("#E7298A", "#66C2A5", "#6A3D9A", "#3288BD", "#FF7F00", "#A6761D")
site_order  <- c("MOOS", "FRCH", "CARI", "POKE", "STRT", "VAUL")

make_coef_plot <- function(metric, resp, xlim_vals, legend_rows = 2) {
  mods <- setNames(lapply(site_order, function(s) get_mod(metric, resp, s)), site_order)
  ok   <- !vapply(mods, is.null, logical(1))
  mods <- mods[ok]
  cols <- site_colors[ok]
  
  if (!length(mods)) {
    message("No models available for ", metric, " ", resp)
    return(invisible(NULL))
  }
  
  lbls <- rev(lapply(names(mods), function(s) {
    m  <- mods[[s]]
    r2 <- tryCatch(r.squaredGLMM(m)[1, ], error = function(e) c(R2m = NA, R2c = NA))
    r2m <- format(r2[["R2m"]], digits = 2)
    r2c <- format(r2[["R2c"]], digits = 2)
    bquote(paste(.(s), " ",
                 R[m]^{2} == .(r2m), ", ",
                 R[c]^{2} == .(r2c), ", ",
                 "n" == .(nobs(m))))
  }))
  
  p <- dwplot(mods, effects = "fixed",
              dot_args = list(size = 6), whisker_args = list(size = 2)) +
    scale_color_manual(labels = lbls, values = cols, drop = FALSE,
                       guide = guide_legend(nrow = legend_rows, byrow = TRUE)) +
    geom_vline(xintercept = 0, lty = 2) +
    xlab("effect size") + xlim(xlim_vals) +
    scale_y_discrete(labels = c(precip.week_z    = "ppt 1 week",
                                precip.month_z   = "ppt 1 month",
                                Intensity_z      = "ppt event intensity",
                                TimeSinceChena_z = "days since snowmelt")) +
    theme_bw() +
    theme(legend.position             = "bottom",
          legend.location             = "panel",   # anchor to plotting panel
          legend.justification.bottom = 0.95,
          legend.direction            = "horizontal",
          legend.margin               = margin(0, 0, 0, 0),
          legend.title                = element_blank(),
          legend.text                 = element_text(size = 14),
          legend.key                  = element_rect(fill = NA, color = NA), # <- no white boxes
          legend.key.width            = unit(0.8, "cm"),
          legend.spacing.x            = unit(0.4, "cm"),
          legend.background           = element_blank(),
          legend.box.background       = element_rect(color = "black", linewidth = 1),
          plot.title   = element_text(face = "bold", hjust = 0.5, size = 22),
          panel.grid   = element_blank(),
          panel.border = element_rect(color = "black", linewidth = 2),
          axis.text    = element_text(size = 22),
          axis.title.x = element_text(size = 22),
          plot.margin  = margin(0.5, 0.5, 0.5, 0.5, "cm"))
  
  for (ext in c("pdf", "jpg")) {
    tryCatch(
      ggsave(file.path(coef_dir,
                       sprintf("FigX_%s_%s_coef_%s.%s", metric, resp, Sys.Date(), ext)),
             p, width = 12, height = 9, units = "in"),
      error = function(e) message("  [coef ggsave failed: ", conditionMessage(e), "]")
    )
  }
  p
}

# =========================================================
# Build coefficient plots
# =========================================================
coef_specs <- tribble(
  ~metric, ~resp,  ~xlim,
  "HI",    "NO3",  c(-0.4,  0.5),
  "HI",    "fDOM", c(-0.4,  0.5),
  "HI",    "SPC",  c(-0.4,  0.5),
  "HI",    "turb", c(-0.25, 0.25),
  "beta",  "NO3",  c(-0.1,  0.1),
  "beta",  "fDOM", c(-0.15, 0.15),
  "beta",  "SPC",  c(-0.1,  0.1),
  "beta",  "turb", c(-0.1,  0.1)
)

pwalk(coef_specs, function(metric, resp, xlim) {
  make_coef_plot(metric, resp, xlim)
})



### TAKE 2 ####
# Convert response variable name to a plotmath expression
resp_expr <- function(resp) {
  switch(resp,
         "NO3"  = quote(NO[3]^"\u2013"),   # subscript 3, superscript en/em dash
         "fDOM" = quote("fDOM"),
         "SPC"  = quote("SPC"),
         "turb" = quote("turb"),
         as.name(resp))
}

build_coef_panel <- function(metric, resp, xlim_vals, show_y_labels = TRUE) {
  mods <- setNames(lapply(site_order, function(s) get_mod(metric, resp, s)), site_order)
  ok   <- !vapply(mods, is.null, logical(1))
  mods <- mods[ok]
  cols <- site_colors[ok]
  
  if (!length(mods)) {
    message("No models available for ", metric, " ", resp)
    return(NULL)
  }
  
  lbls <- rev(lapply(names(mods), function(s) {
    m  <- mods[[s]]
    r2 <- tryCatch(r.squaredGLMM(m)[1, ], error = function(e) c(R2m = NA, R2c = NA))
    r2m <- format(r2[["R2m"]], digits = 2)
    r2c <- format(r2[["R2c"]], digits = 2)
    bquote(paste(.(s), " ",
                 R[m]^{2} == .(r2m), ", ",
                 R[c]^{2} == .(r2c), ", ",
                 "n" == .(nobs(m))))
  }))
  
  # Title: "HI-fDOM" or "β-fDOM"
  r_expr <- resp_expr(resp)
  panel_title <- if (metric == "HI") {
    bquote("HI-" * .(r_expr))
  } else {
    bquote(beta * "-" * .(r_expr))
  }
  
  p <- dwplot(mods, effects = "fixed",
              dot_args = list(size = 6), whisker_args = list(size = 2)) +
    scale_color_manual(labels = lbls, values = cols, drop = FALSE,
                       guide = guide_legend(nrow = 2, byrow = TRUE)) +
    geom_vline(xintercept = 0, lty = 2) +
    xlab("effect size") +
    xlim(xlim_vals) +
    scale_y_discrete(labels = c(precip.week_z    = "ppt 1 week",
                                precip.month_z   = "ppt 1 month",
                                Intensity_z      = "ppt event intensity",
                                TimeSinceChena_z = "days since snowmelt")) +
    ggtitle(panel_title) +
    theme_bw() +
    theme(legend.position             = "bottom",
          legend.location             = "panel",
          legend.justification.bottom = 0.95,
          legend.direction            = "horizontal",
          legend.title                = element_blank(),
          legend.text                 = element_text(size = 10),   # smaller text
          legend.key                  = element_rect(fill = NA, color = NA),
          legend.key.width            = unit(0.5, "cm"),           # narrower keys
          legend.key.height           = unit(0.4, "cm"),
          legend.spacing.x            = unit(0.15, "cm"),          # tighter x spacing
          legend.spacing.y            = unit(0.1, "cm"),
          legend.margin               = margin(2, 4, 2, 4),
          legend.background           = element_blank(),
          legend.box.background       = element_rect(color = "black", linewidth = 1),
          plot.title   = element_text(face = "bold", hjust = 0.5, size = 20),
          panel.grid   = element_blank(),
          panel.border = element_rect(color = "black", linewidth = 2),
          axis.text    = element_text(size = 18),
          axis.title.x = element_text(size = 18),
          plot.margin  = margin(0.3, 0.6, 0.3, 0.3, "cm"))
  
  if (!show_y_labels) {
    p <- p + theme(axis.text.y  = element_blank(),
                   axis.ticks.y = element_blank())
  }
  p
}

make_combined_coef_plot <- function(resp, xlim_hi, xlim_beta) {
  p_hi   <- build_coef_panel("HI",   resp, xlim_hi,   show_y_labels = TRUE)
  p_beta <- build_coef_panel("beta", resp, xlim_beta, show_y_labels = FALSE)
  
  if (is.null(p_hi) && is.null(p_beta)) return(invisible(NULL))
  
  combined <- (p_hi | p_beta) +
    plot_annotation(tag_levels = "A") &
    theme(plot.tag          = element_text(face = "bold", size = 22),
          plot.tag.position = c(0.02, 0.98))
  
  for (ext in c("pdf", "jpg")) {
    tryCatch(
      ggsave(file.path(coef_dir,
                       sprintf("FigX_HI_beta_%s_coef_%s.%s", resp, Sys.Date(), ext)),
             combined, width = 18, height = 9, units = "in"),
      error = function(e) message("  [coef ggsave failed: ", conditionMessage(e), "]")
    )
  }
  combined
}

# ---- Build one combined figure per response variable ----
combined_specs <- tribble(
  ~resp,  ~xlim_hi,          ~xlim_beta,
  "NO3",  c(-0.4,  0.5),     c(-0.1,  0.1),
  "fDOM", c(-0.4,  0.5),     c(-0.15, 0.15),
  "SPC",  c(-0.4,  0.5),     c(-0.1,  0.1),
  "turb", c(-0.25, 0.25),    c(-0.1,  0.1)
)

pwalk(combined_specs, function(resp, xlim_hi, xlim_beta) {
  make_combined_coef_plot(resp, xlim_hi, xlim_beta)
})
