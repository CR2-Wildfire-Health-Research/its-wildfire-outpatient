# ==============================================================================
# 08_its.R
# ==============================================================================
# Purpose:  interrupted time series (ITS) of each outcome of each facility
#           group, and its tables and figures.
#
# Model (functions/its.R): negative binomial regression with a linear trend,
# day of the week, month, a pulse indicator (days 0-6 after the event) and a
# post indicator (days 0-30); Newey-West standard errors (lag 7). The windows
# overlap: on days 0-6 the effect is pulse + post. Hospital centers exclude
# Sundays and holidays (eliminar_domingos = TRUE); outpatient centers exclude
# holidays. Effects: percent change of each coefficient (Wald 95% CI) and
# cumulative change against the counterfactual without the event over 7 and
# 31 days (95% CI from 2,000 parametric simulations).
#
# Requires: 00_settings.R, functions/its.R and 07_imputation.R
# Inputs:   data/processed/07_data_imputed.RData
# Outputs:  data/output/08_its_results.RData (one list per facility group and
#           data type, with one its_nb() result per outcome)
#           results/tables/08_its/   its_estimates.csv (all estimates,
#                                     numeric) and T1-T3 (.csv and .docx)
#           results/figures/08_its/  F1-F4 (F1 and F2 also by region: _VR, _MR)
# ==============================================================================

source("code/00_settings.R")
source("code/functions/its.R")
library(patchwork)
load(file.path(DIR_PROCESSED, "07_data_imputed.RData"))

TAB_DIR <- out_dir(DIR_TABLES,  "08_its")
FIG_DIR <- out_dir(DIR_FIGURES, "08_its")

# ==============================================================================
# CONSULTATIONS
# ==============================================================================

result_valpo_cons_bupa <- lapply(
  cols_cons,
  function(v)
    its_nb(valpo_cons_bupa, v,
           fecha_evento,
           eliminar_domingos = TRUE)
)
names(result_valpo_cons_bupa) <- cols_cons

result_stgo_cons_bupa <- lapply(
  cols_cons,
  function(v)
    its_nb(stgo_cons_bupa, v,
           fecha_evento,
           eliminar_domingos = TRUE)
)
names(result_stgo_cons_bupa) <- cols_cons

result_valpo_cons_inte <- lapply(
  cols_cons,
  function(v)
    its_nb(valpo_cons_inte, v,
           fecha_evento,
           eliminar_domingos = FALSE)
)
names(result_valpo_cons_inte) <- cols_cons

result_stgo_cons_inte1 <- lapply(
  cols_cons,
  function(v)
    its_nb(stgo_cons_inte1, v,
           fecha_evento,
           eliminar_domingos = FALSE)
)
names(result_stgo_cons_inte1) <- cols_cons

result_stgo_cons_inte2 <- lapply(
  cols_cons,
  function(v)
    its_nb(stgo_cons_inte2, v,
           fecha_evento,
           eliminar_domingos = FALSE)
)
names(result_stgo_cons_inte2) <- cols_cons

# ==============================================================================
# DIAGNOSES
# ==============================================================================

result_valpo_diag_bupa <- lapply(
  cols_diag,
  function(v)
    its_nb(valpo_diag_bupa, v,
           fecha_evento,
           eliminar_domingos = TRUE)
)
names(result_valpo_diag_bupa) <- cols_diag

result_stgo_diag_bupa <- lapply(
  cols_diag,
  function(v)
    its_nb(stgo_diag_bupa, v,
           fecha_evento,
           eliminar_domingos = TRUE)
)
names(result_stgo_diag_bupa) <- cols_diag

result_valpo_diag_inte <- lapply(
  cols_diag,
  function(v)
    its_nb(valpo_diag_inte, v,
           fecha_evento,
           eliminar_domingos = FALSE)
)
names(result_valpo_diag_inte) <- cols_diag

result_stgo_diag_inte1 <- lapply(
  cols_diag,
  function(v)
    its_nb(stgo_diag_inte1, v,
           fecha_evento,
           eliminar_domingos = FALSE)
)
names(result_stgo_diag_inte1) <- cols_diag

result_stgo_diag_inte2 <- lapply(
  cols_diag,
  function(v)
    its_nb(stgo_diag_inte2, v,
           fecha_evento,
           eliminar_domingos = FALSE)
)
names(result_stgo_diag_inte2) <- cols_diag

# ==============================================================================
# SAVE
# ==============================================================================

save(
  fecha_evento,
  result_valpo_cons_bupa, result_stgo_cons_bupa,
  result_valpo_cons_inte, result_stgo_cons_inte1, result_stgo_cons_inte2,
  result_valpo_diag_bupa, result_stgo_diag_bupa,
  result_valpo_diag_inte, result_stgo_diag_inte1, result_stgo_diag_inte2,
  file = file.path(DIR_OUTPUT, "08_its_results.RData")
)

# ==============================================================================
# ESTIMATES (numeric, one row per facility group, outcome and window)
# ==============================================================================

# All results in one list: series -> outcome -> its_nb() result
res_by_series <- list(
  "VR-HC"           = c(result_valpo_cons_bupa, result_valpo_diag_bupa),
  "VR-OMC"          = c(result_valpo_cons_inte, result_valpo_diag_inte),
  "MR-HC"           = c(result_stgo_cons_bupa,  result_stgo_diag_bupa),
  "MR-OMC-high"     = c(result_stgo_cons_inte1, result_stgo_diag_inte1),
  "MR-OMC-standard" = c(result_stgo_cons_inte2, result_stgo_diag_inte2)
)

WINDOW_LABELS <- c(pulse = "Pulse (days 0\u20136)", post = "Post (days 0\u201330)")
CUM_LABELS    <- c(pulse = "First 7 days (days 0\u20136)", post = "First 31 days (days 0\u201330)")

its_estimates <- imap_dfr(res_by_series, function(rl, serie) {
  imap_dfr(rl, function(res, nm) {
    co <- res$tabla_coef
    im <- res$impacto
    tibble(
      series             = SERIES_LABELS[[serie]],
      outcome            = OUTCOME_LABELS[[nm]],
      outcome_id         = nm,
      parameter          = co$parameter,
      window             = unname(WINDOW_LABELS[co$parameter]),
      coef_log           = co$estimate,
      coef_se            = co$se,
      pct_change         = 100 * (exp(co$estimate) - 1),
      pct_ci_low         = 100 * (exp(co$ci_low) - 1),
      pct_ci_high        = 100 * (exp(co$ci_high) - 1),
      p_value            = co$p,
      cumulative_days    = im$window_days,
      cumulative_n       = im$impact_abs,
      cumulative_ci_low  = im$ci_low,
      cumulative_ci_high = im$ci_high,
      cumulative_pct     = im$impact_rel_pct
    )
  })
}) %>%
  mutate(series  = factor(series, levels = SERIES_LABELS),
         outcome = factor(outcome, levels = OUTCOME_LABELS)) %>%
  arrange(series, outcome, parameter != "pulse")

write_excel_csv(its_estimates %>% select(-outcome_id),
                file.path(TAB_DIR, "its_estimates.csv"))

period <- period_note(unlist(map(res_by_series, ~ map(.x, ~ as.character(range(.x$data$fecha))))) %>%
                        as.Date())

NOTE_MODEL <- paste0(
  "Model: negative binomial regression for each series with a linear trend, day of the week, ",
  "month, a pulse indicator (days 0\u20136 after the event) and a post indicator (days 0\u201330), ",
  "with Newey-West standard errors (lag 7). Day 0: ", lab_date_long(fecha_evento), ". Hospital ",
  "centers (HC) exclude Sundays and holidays; outpatient medical centers (OMC) exclude holidays."
)
NOTE_BOLD <- "Bold: the 95% CI excludes 0."

# ==============================================================================
# TABLES
# ==============================================================================

# Rows = facility group x window; columns = outcomes
its_table <- function(value_fun, bold_fun, row_labels) {
  long <- its_estimates %>%
    mutate(row   = unname(row_labels[parameter]),
           value = value_fun(.), bold = bold_fun(.))
  df <- long %>%
    select(series, row, outcome_id, value) %>%
    pivot_wider(names_from = outcome_id, values_from = value) %>%
    mutate(series = as.character(series)) %>%
    select(series, row, all_of(names(OUTCOME_LABELS)))
  bold <- long %>%
    select(series, row, outcome_id, bold) %>%
    pivot_wider(names_from = outcome_id, values_from = bold) %>%
    select(all_of(names(OUTCOME_LABELS)))
  list(df = df, bold = cbind(FALSE, FALSE, as.matrix(bold)))
}

TAB_LABELS <- function(second) c(series = "Facility group", row = second, OUTCOME_LABELS)
TAB_WIDTHS <- c(1.8, 1.9, rep(1.45, 5))

# --- T1: percent change -------------------------------------------------------
t1 <- its_table(function(d) fmt_ci(d$pct_change, d$pct_ci_low, d$pct_ci_high, 1),
                function(d) d$pct_ci_low > 0 | d$pct_ci_high < 0,
                WINDOW_LABELS)
save_table(t1, TAB_DIR, "its_T1_percent_change",
           "Table 1. Percent change in daily counts after the megafire, by facility group and outcome.",
           c("Cell: % change (95% CI) = 100 \u00d7 (exp(coefficient) \u2212 1); Wald 95% CI with Newey-West errors.",
             paste0("Pulse: additional change on days 0\u20136; post: change on days 0\u201330. On days ",
                    "0\u20136 both terms apply."),
             NOTE_BOLD, NOTE_MODEL, NOTE_OUTCOMES, NOTE_SERIES, period),
           labels = TAB_LABELS("Term"), widths = TAB_WIDTHS)

# --- T2: cumulative change ----------------------------------------------------
t2 <- its_table(function(d) fmt_ci(d$cumulative_n, d$cumulative_ci_low, d$cumulative_ci_high, 0),
                function(d) d$cumulative_ci_low > 0 | d$cumulative_ci_high < 0,
                CUM_LABELS)
save_table(t2, TAB_DIR, "its_T2_cumulative_change",
           "Table 2. Cumulative change in counts against the counterfactual without the megafire, by facility group and outcome.",
           c(paste0("Cell: sum over the window of fitted minus counterfactual counts (95% CI from ",
                    "2,000 parametric simulations of the coefficients). The counterfactual sets ",
                    "pulse = post = 0; the first 7 days include both terms."),
             NOTE_BOLD, NOTE_MODEL, NOTE_OUTCOMES, NOTE_SERIES, period),
           labels = TAB_LABELS("Window"), widths = TAB_WIDTHS)

# --- T3: model summary --------------------------------------------------------
LB_LAG <- 14
model_summary <- imap_dfr(res_by_series, function(rl, serie) {
  imap_dfr(rl, function(res, nm) {
    r <- residuals(res$modelo, type = "pearson")
    tibble(series = SERIES_LABELS[[serie]], outcome = nm,
           days = nrow(res$data), mean_n = mean(res$data[[nm]]),
           theta = res$modelo$theta,
           lb_p = Box.test(r, lag = LB_LAG, type = "Ljung-Box")$p.value)
  })
})
t3_long <- model_summary %>%
  mutate(series = factor(series, levels = SERIES_LABELS)) %>%
  transmute(series, outcome,
            Days = fmt_n(days), `Mean daily count` = fmt_num(mean_n, 1),
            theta = fmt_num(theta, 1),
            `Ljung-Box p` = if_else(lb_p < 0.001, "< 0.001", fmt_num(lb_p, 3))) %>%
  pivot_longer(-c(series, outcome), names_to = "row", values_to = "value") %>%
  mutate(row = recode(row, theta = "\u03b8"),
         row = factor(row, levels = c("Days", "Mean daily count", "\u03b8", "Ljung-Box p"))) %>%
  arrange(series, row)
t3 <- list(df = t3_long %>%
             pivot_wider(names_from = outcome, values_from = value) %>%
             mutate(series = as.character(series), row = as.character(row)) %>%
             select(series, row, all_of(names(OUTCOME_LABELS))))
save_table(t3, TAB_DIR, "its_T3_model_summary",
           "Table 3. Summary of the ITS models, by facility group and outcome.",
           c(paste0("Days: days in the model (operational days). \u03b8: dispersion parameter of the ",
                    "negative binomial (larger = closer to Poisson). Ljung-Box p: test of ",
                    "autocorrelation of the Pearson residuals up to lag ", LB_LAG, " days; the ",
                    "Newey-West errors account for it."),
             NOTE_MODEL, NOTE_SERIES, period),
           labels = TAB_LABELS("Statistic"), widths = TAB_WIDTHS)

save_all_tables(TAB_DIR, "its_tables")

# ==============================================================================
# FIGURES
# ==============================================================================

ZOOM_BEFORE <- 30
ZOOM_AFTER  <- 40
SHADE_LABELS <- c(pulse = "Days 0\u20136 (pulse and post)", post = "Days 7\u201330 (post only)")
COL_SHADE <- set_names(c("#F6B26B", "#FCE5CD"), SHADE_LABELS)
COL_CF    <- "#2B2B2B" # counterfactual

fig_caption <- function(...) {
  paste(c(..., NOTE_MODEL, paste0("Unit: day. ", period)), collapse = "\n")
}

# --- F1/F2: observed, fitted and counterfactual around the event --------------
REGIONS <- list(
  all = list(series = names(SERIES_LABELS),
             subtitle = "Valpara\u00edso Region (VR) and Metropolitan Region (MR)"),
  VR  = list(series = c("VR-HC", "VR-OMC"),
             subtitle = "Valpara\u00edso Region (VR), direct impact zone"),
  MR  = list(series = c("MR-HC", "MR-OMC-high", "MR-OMC-standard"),
             subtitle = "Metropolitan Region (MR), smoke impact zone")
)

# width: figure width in inches. It sets the extra room on the right of the x
# axis so that the label (top right) fits beside the shaded windows.
plot_counterfactual <- function(outcomes, unit, region = "all", width = 14) {
  
  keep <- REGIONS[[region]]$series
  
  # The label (top right) needs free space after day 30. Instead of leaving the
  # right side of the axis empty, more days after the event are shown, so that
  # the series fill the panel. frac: share of the panel width taken by the label
  # (about 1.1 in plus margin), from the figure width and the number of columns.
  frac       <- min(0.6, 1.15 / ((width - 1) / length(keep)))
  free_need  <- frac * (ZOOM_BEFORE + POST_DAYS[2] + 0.5) / (1 - frac) # days after day 30
  zoom_after <- max(ZOOM_AFTER, ceiling(POST_DAYS[2] + 0.5 + free_need))
  d <- imap_dfr(res_by_series[keep], function(rl, serie) {
    map_dfr(outcomes, function(nm) {
      rl[[nm]]$data %>%
        transmute(fecha, n = .data[[nm]],
                  fit = pred_obs, fit_lo = pred_obs_low, fit_hi = pred_obs_high,
                  cf = pred_cf, cf_lo = pred_cf_low, cf_hi = pred_cf_high) %>%
        mutate(series = SERIES_LABELS[[serie]], col = OUTCOME_LABELS[[nm]])
    })
  }) %>%
    filter(between(fecha, fecha_evento - ZOOM_BEFORE, fecha_evento + zoom_after)) %>%
    mutate(series = factor(series, levels = SERIES_LABELS[keep]),
           col    = factor(col, levels = OUTCOME_LABELS[outcomes]))
  dcf <- d %>% filter(between(fecha, fecha_evento, fecha_evento + POST_DAYS[2]))
  
  ann <- its_estimates %>%
    filter(outcome_id %in% outcomes, series %in% SERIES_LABELS[keep]) %>%
    mutate(series = factor(as.character(series), levels = SERIES_LABELS[keep])) %>%
    mutate(col = factor(as.character(outcome), levels = OUTCOME_LABELS[outcomes]),
           term = if_else(parameter == "pulse", "Pulse", "Post")) %>%
    group_by(series, col) %>%
    summarise(label = paste0(term, ": ", fmt_num(pct_change, 1), "% (",
                             fmt_num(pct_ci_low, 1), " to ", fmt_num(pct_ci_high, 1), ")",
                             collapse = "\n"),
              .groups = "drop")
  
  shade <- tibble(window = factor(SHADE_LABELS, levels = SHADE_LABELS),
                  xmin = fecha_evento + c(0, 7) - 0.5, xmax = fecha_evento + c(6, 30) + 0.5)
  
  ggplot(d, aes(x = fecha)) +
    geom_rect(data = shade, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = window),
              inherit.aes = FALSE, alpha = 0.85) +
    event_line() +
    geom_ribbon(data = dcf, aes(ymin = cf_lo, ymax = cf_hi), fill = "grey45", alpha = 0.22) +
    # 95% CI only inside the effect period (days 0-30)
    geom_ribbon(data = filter(d, between(fecha, fecha_evento, fecha_evento + POST_DAYS[2])),
                aes(ymin = fit_lo, ymax = fit_hi, fill = col), alpha = 0.18) +
    geom_point(aes(y = n, color = col), size = 0.7, alpha = 0.7) +
    geom_line(aes(y = fit, color = col, linetype = "fit"), linewidth = 0.55) +
    geom_line(data = dcf, aes(y = cf, linetype = "cf"), color = COL_CF, linewidth = 0.45) +
    # Label in the top right corner, to the right of the shaded windows
    geom_label(data = ann, aes(x = as.Date(Inf), y = Inf, label = label),
               inherit.aes = FALSE, hjust = 1, vjust = 1, size = 1.9, color = "grey15",
               fill = "white", label.size = 0, label.padding = unit(1.2, "pt"), lineheight = 0.95) +
    facet_outcome_series(ncol = length(keep)) +
    scale_fill_manual(values = c(COL_SHADE, COL_OUTCOME), breaks = names(COL_SHADE), name = NULL) +
    scale_color_manual(values = COL_OUTCOME, guide = "none") +
    scale_linetype_manual(values = c(fit = "solid", cf = "22"), breaks = c("fit", "cf"),
                          labels = c(fit = "Model fit (95% CI)",
                                     cf  = "Expected without the megafire (95% CI)"),
                          name = NULL) +
    guides(linetype = guide_legend(override.aes = list(color = c("grey35", COL_CF)), order = 1),
           fill = guide_legend(order = 2)) +
    scale_x_date(labels = lab_day, date_breaks = "3 weeks", expand = expansion(mult = 0.01)) +
    scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0.03, 0.32)),
                       limits = c(0, NA)) +
    labs(title = paste("Observed daily", tolower(unit), "and expected without the megafire"),
         subtitle = REGIONS[[region]]$subtitle,
         x = NULL, y = paste(unit, "per day"),
         caption = fig_caption(
           paste0("Points: observed daily counts (", ZOOM_BEFORE, " days before to ", zoom_after,
                  " days after the event). Coloured line: model fit; dark dashed line: expected ",
                  "without the megafire (counterfactual), days 0\u201330. Bands: 95% CI, only in the effect period, days 0\u201330 (delta method, ",
                  "Newey-West covariance)."),
           paste0(CAPTION_EVENT, " Labels: % change of the pulse and post terms (95% CI)."))) +
    theme_cr2()
}

# All facility groups, and one version per region (larger panels)
save_fig(plot_counterfactual(OUTCOMES_CONS, "Consultations", width = 14), FIG_DIR,
         "its_F1_consultations_counterfactual", width = 14, height = 8.5)
save_fig(plot_counterfactual(OUTCOMES_DIAG, "Diagnoses", width = 14), FIG_DIR,
         "its_F2_diagnoses_counterfactual", width = 14, height = 6.5)

for (r in c("VR", "MR")) {
  w <- if (r == "VR") 9 else 12
  save_fig(plot_counterfactual(OUTCOMES_CONS, "Consultations", r, w), FIG_DIR,
           paste0("its_F1_consultations_counterfactual_", r), width = w, height = 10)
  save_fig(plot_counterfactual(OUTCOMES_DIAG, "Diagnoses", r, w), FIG_DIR,
           paste0("its_F2_diagnoses_counterfactual_", r), width = w, height = 7.5)
}

# --- F3: percent change by term, facility group and outcome -------------------
f3 <- its_estimates %>%
  mutate(series = factor(series, levels = rev(SERIES_LABELS)),
         window = factor(window, levels = WINDOW_LABELS),
         sig    = pct_ci_low > 0 | pct_ci_high < 0)

p3 <- ggplot(f3, aes(x = pct_change, y = series, color = outcome)) +
  geom_vline(xintercept = 0, color = "grey35", linewidth = 0.4) +
  geom_linerange(aes(xmin = pct_ci_low, xmax = pct_ci_high), linewidth = 0.6) +
  geom_point(aes(shape = sig), size = 2, fill = "white", stroke = 0.8) +
  geom_text(aes(label = fmt_num(pct_change, 1)), vjust = -0.9, size = 2.3, color = "grey20") +
  facet_grid(outcome ~ window, labeller = labeller(outcome = label_wrap_gen(14))) +
  scale_color_manual(values = COL_OUTCOME, guide = "none") +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 21), guide = "none") +
  scale_x_continuous(labels = function(x) paste0(fmt_num(x, 0), "%")) +
  labs(title = "Percent change in daily counts after the megafire",
       subtitle = "Valpara\u00edso Region (VR) and Metropolitan Region (MR)",
       x = "% change (95% CI)", y = NULL,
       caption = fig_caption(
         paste0("Point: % change = 100 \u00d7 (exp(coefficient) \u2212 1); line: Wald 95% CI with ",
                "Newey-West errors. Filled point: the 95% CI excludes 0."),
         paste0("Pulse: additional change on days 0\u20136; post: change on days 0\u201330. On days ",
                "0\u20136 both terms apply."))) +
  theme_cr2() +
  theme(strip.text.y = element_text(angle = 0, hjust = 0))

save_fig(p3, FIG_DIR, "its_F3_percent_change", width = 11, height = 10)

# --- F4: cumulative change (n) by window, facility group and outcome ---------
# Same layout as F3. One row of panels per outcome, each with its own x axis
# (counts differ a lot between outcomes), stacked with patchwork.
f4 <- its_estimates %>%
  mutate(series = factor(series, levels = rev(SERIES_LABELS)),
         window = factor(unname(CUM_LABELS[parameter]), levels = CUM_LABELS),
         sig    = cumulative_ci_low > 0 | cumulative_ci_high < 0)

f4_row <- function(o, last) {
  ggplot(filter(f4, outcome == o), aes(x = cumulative_n, y = series, color = outcome)) +
    geom_vline(xintercept = 0, color = "grey35", linewidth = 0.4) +
    geom_linerange(aes(xmin = cumulative_ci_low, xmax = cumulative_ci_high), linewidth = 0.6) +
    geom_point(aes(shape = sig), size = 2, fill = "white", stroke = 0.8) +
    geom_text(aes(label = fmt_n(cumulative_n)), vjust = -0.9, size = 2.3, color = "grey20") +
    facet_grid(outcome ~ window, scales = "free_x",
               labeller = labeller(outcome = label_wrap_gen(14))) +
    scale_color_manual(values = COL_OUTCOME, guide = "none") +
    scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 21), guide = "none") +
    scale_x_continuous(labels = fmt_n, breaks = scales::breaks_pretty(n = 4)) +
    labs(x = if (last) "Cumulative change, n (95% CI)" else NULL, y = NULL) +
    theme_cr2() +
    theme(strip.text.y = element_text(angle = 0, hjust = 0),
          strip.text.x = if (o == levels(f4$outcome)[1]) element_text() else element_blank())
}

f4_outcomes <- intersect(levels(f4$outcome), unique(as.character(f4$outcome)))
p4 <- wrap_plots(imap(f4_outcomes, ~ f4_row(.x, .y == length(f4_outcomes))), ncol = 1) +
  plot_annotation(
    title = "Cumulative change in daily counts after the megafire",
    subtitle = "Valpara\u00edso Region (VR) and Metropolitan Region (MR)",
    caption = paste(str_wrap(str_split(fig_caption(
      paste0("Point: cumulative difference between the fitted and the expected counts without the ",
             "megafire; line: 95% CI by parametric simulation (2,000 draws). Filled point: the 95% CI excludes 0."),
      "The x axis differs between rows."), "\n")[[1]], width = 11 * 17), collapse = "\n"),
    theme = theme_cr2())

save_fig(p4, FIG_DIR, "its_F4_cumulative_change", width = 11, height = 10)