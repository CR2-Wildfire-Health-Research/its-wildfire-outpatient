# ==============================================================================
# 09_paper-figures-tables.R
# ==============================================================================
# Purpose:  figures and tables of the manuscript, from the results of the
#           previous scripts (the models are not fitted again here):
#             Main text:      Figure 2 (summer PM2.5), Figure 3 (ITS, total
#                             consultations), Figure 4 (relative impacts)
#             Supplementary:  Figures S1 (adult and pediatric consultations)
#                             and S2 (respiratory and circulatory diagnoses),
#                             Tables S1 (demand), S2 (characteristics), S3
#                             (impacts on total consultations), S4 (relative
#                             impacts), S5 (absolute impacts) and S6 (days
#                             filled in the series)
#           Figure 1 (study area map) was made in QGIS; it is a static file in
#           results/figures/09_paper-figures-tables/.
# Requires: 00_settings.R, 03_descriptive-cases.R, 05_prepare-series.R,
#           07_imputation.R and 08_its.R
# Inputs:   data/output/08_its_results.RData       ITS models (08)
#           data/processed/05_series.RData          daily series (05)
#           data/processed/03_paper_inputs.RData    consultations by age group
#                                                   and characteristics (03)
#           results/tables/07_imputation/imputation_summary.csv (07)
#           data/raw/pm25_vina.csv and pm25_santiago.csv: daily PM2.5 of the
#           Viña del Mar and Parque O'Higgins stations (SINCA, public)
# Outputs:  results/figures/09_paper-figures-tables/Figure_2-4, Figure_S1-S2.png
#           results/tables/09_paper-figures-tables/Table_S1-S6
#           (.csv and .docx) and paper_tables.docx
# ==============================================================================

source("code/00_settings.R")
library(patchwork)

TAB_DIR <- out_dir(DIR_TABLES,  "09_paper-figures-tables")
FIG_DIR <- out_dir(DIR_FIGURES, "09_paper-figures-tables")

load(file.path(DIR_OUTPUT, "08_its_results.RData"))
load(file.path(DIR_PROCESSED, "05_series.RData"))
load(file.path(DIR_PROCESSED, "03_paper_inputs.RData"))

# ==============================================================================
# LABELS (order of the manuscript)
# ==============================================================================

CENTERS <- c("VR-OMC", "VR-HC", "MR-High-complexity OMC", "MR-Standard OMC", "MR-HC")
# internal series name (05, 07, 08) -> label of the manuscript
SERIES_TO_CENTER <- c("VR-HC" = "VR-HC", "VR-OMC" = "VR-OMC", "MR-HC" = "MR-HC",
                      "MR-OMC-high" = "MR-High-complexity OMC",
                      "MR-OMC-standard" = "MR-Standard OMC",
                      "MR-High-complexity OMC" = "MR-High-complexity OMC",
                      "MR-Standard OMC" = "MR-Standard OMC")
REGION_OF <- function(center) if_else(str_starts(center, "VR"), "Valpara\u00edso Region",
                                      "Metropolitan Region")

PAPER_OUTCOMES <- c(total_consultas      = "Total consultations",
                    consultas_adulto     = "Adult consultations",
                    consultas_pediatrica = "Pediatric consultations",
                    diag_respiratorio    = "Respiratory diagnoses",
                    diag_cardiovascular  = "Circulatory diagnoses")
COL_PAPER <- set_names(unname(COL_OUTCOME), PAPER_OUTCOMES)
SHORT_OUTCOMES <- c(consultas_adulto = "Adult", consultas_pediatrica = "Pediatric",
                    diag_respiratorio = "Respiratory", diag_cardiovascular = "Circulatory")

NOTE_ABBR <- paste0("VR: Valpara\u00edso Region; MR: Metropolitan Region; OMC: outpatient ",
                    "medical center; HC: hospital center.")
NOTE_WINDOWS <- paste0(
  "Pulse: days 0\u20136 after the megafire (", date_span(fecha_evento, fecha_evento + 6),
  "); Post: days 0\u201330 (", date_span(fecha_evento, fecha_evento + 30), ").")
NOTE_MODEL_PAPER <- paste0(
  "Negative binomial regression for each series with a linear trend, day of the week, month, ",
  "a pulse indicator (days 0\u20136) and a post indicator (days 0\u201330); 95% CI with ",
  "Newey-West standard errors (lag 7). Hospital centers exclude Sundays and holidays; ",
  "outpatient centers exclude holidays.")

# All models: center -> outcome -> its_nb() result
models <- list(
  "VR-OMC"                 = c(result_valpo_cons_inte, result_valpo_diag_inte),
  "VR-HC"                  = c(result_valpo_cons_bupa, result_valpo_diag_bupa),
  "MR-High-complexity OMC" = c(result_stgo_cons_inte1, result_stgo_diag_inte1),
  "MR-Standard OMC"        = c(result_stgo_cons_inte2, result_stgo_diag_inte2),
  "MR-HC"                  = c(result_stgo_cons_bupa,  result_stgo_diag_bupa)
)

# ==============================================================================
# IMPACTS (relative: coefficient; absolute: cumulative over 7 and 31 days)
# ==============================================================================

impacts <- imap_dfr(models, function(rl, center) {
  imap_dfr(rl, function(res, outcome) {
    cf <- res$tabla_coef
    im <- res$impacto
    tibble(term = c("Pulse", "Post"), param = c("pulse", "post"), days = c(7, 31)) %>%
      mutate(
        rel    = 100 * (exp(cf$estimate[match(param, cf$parameter)]) - 1),
        rel_lo = 100 * (exp(cf$ci_low[match(param, cf$parameter)])  - 1),
        rel_hi = 100 * (exp(cf$ci_high[match(param, cf$parameter)]) - 1),
        abs    = im$impact_abs[match(days, im$window_days)],
        abs_lo = im$ci_low[match(days, im$window_days)],
        abs_hi = im$ci_high[match(days, im$window_days)],
        center = center, outcome = outcome)
  })
}) %>%
  mutate(rel_sig = rel_lo > 0 | rel_hi < 0,
         abs_sig = abs_lo > 0 | abs_hi < 0,
         center  = factor(center, levels = CENTERS),
         term    = factor(term, levels = c("Pulse", "Post")))

fmt_rel <- function(x, lo, hi) paste0(fmt_num(x, 1), "% (", fmt_num(lo, 1), ", ", fmt_num(hi, 1), ")")
fmt_abs <- function(x, lo, hi) paste0(fmt_n(x), " (", fmt_n(lo), ", ", fmt_n(hi), ")")
fmt_med <- function(x) paste0(fmt_n(median(x)), " (", fmt_n(quantile(x, 0.25)), "\u2013",
                              fmt_n(quantile(x, 0.75)), ")")
fmt_np  <- function(n, total) paste0(fmt_n(n), " (", fmt_num(100 * n / total, 1), ")")

# ==============================================================================
# FIGURE 2: PM2.5 IN JANUARY AND FEBRUARY 2024, VIÑA DEL MAR AND PARQUE O'HIGGINS
# ==============================================================================
# SINCA files: first column date (YYMMDD), then hour and the validated,
# preliminary and non-validated records. The validated value is used and, if
# missing, the preliminary and then the non-validated one.

read_sinca <- function(path) {
  if (!file.exists(path)) stop("File not found: ", path, " (see data/README.md)")
  lines <- readLines(path, encoding = "latin1", warn = FALSE)
  sep   <- if (str_detect(lines[1], ";")) ";" else ","
  d <- read.table(text = lines[-1], sep = sep, fill = TRUE, colClasses = "character",
                  quote = "\"", strip.white = TRUE, comment.char = "")
  num <- function(v) suppressWarnings(as.numeric(str_replace(v, ",", ".")))
  raw_date <- str_extract(d[[1]], "\\d{6,8}")
  fecha <- if_else(nchar(raw_date) == 6, ymd(paste0("20", raw_date), quiet = TRUE),
                   ymd(raw_date, quiet = TRUE))
  tibble(fecha = fecha, pm25 = coalesce(num(d[[3]]), num(d[[4]]), num(d[[5]]))) %>%
    filter(!is.na(fecha))
}

# January and February 2024, with the days of the megafire shaded
FIRE_2024 <- as.Date(c("2024-02-02", "2024-02-05"))

STATIONS <- c(vina = "Vi\u00f1a del Mar (Valpara\u00edso Region)",
              stgo = "Parque O'Higgins, Santiago (Metropolitan Region)")

pm25 <- bind_rows(
  read_sinca(file.path(DIR_RAW, "pm25_vina.csv"))     %>% mutate(station = STATIONS[["vina"]]),
  read_sinca(file.path(DIR_RAW, "pm25_santiago.csv")) %>% mutate(station = STATIONS[["stgo"]])
) %>%
  filter(fecha >= as.Date("2024-01-01"), fecha <= as.Date("2024-02-29")) %>%
  group_by(station, fecha) %>% summarise(pm25 = mean(pm25, na.rm = TRUE), .groups = "drop") %>%
  # complete the calendar so that days without data show as gaps in the line
  complete(station, fecha = seq(as.Date("2024-01-01"), as.Date("2024-02-29"), by = "day")) %>%
  mutate(pm25 = if_else(is.nan(pm25), NA_real_, pm25),
         station = factor(station, levels = unname(STATIONS)))

# Style of the manuscript figures (draft): theme_minimal, observed points in
# grey, model fit in blue, counterfactual in red dashed, dotted line on the
# first day of the megafire.
COL_FIT <- "blue"
COL_CF  <- "red"
theme_paper <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(plot.title       = element_text(face = "bold", hjust = 0.5, size = base_size + 2),
          plot.subtitle    = element_text(hjust = 0.5, colour = "grey40"),
          plot.caption     = element_text(hjust = 0, size = 8, colour = "grey30"),
          plot.caption.position = "plot",
          axis.text        = element_text(colour = "black"),
          axis.title       = element_text(colour = "grey20"),
          strip.text       = element_text(face = "bold"),
          panel.grid.minor = element_blank())
}
wrap_caption <- function(x, width) paste(str_wrap(str_split(x, "\n")[[1]], width = round(width * 17)),
                                         collapse = "\n")
save_paper_fig <- function(p, name, width, height) {
  path <- file.path(FIG_DIR, paste0(name, ".png"))
  ggsave(path, p, width = width, height = height, dpi = FIG_DPI, bg = "white")
  message("Saved: ", path)
}

fig2 <- ggplot(pm25, aes(fecha, pm25)) +
  annotate("rect", xmin = FIRE_2024[1] - 0.5, xmax = FIRE_2024[2] + 0.5, ymin = -Inf, ymax = Inf,
           fill = "red", alpha = 0.15) +
  geom_line(colour = "#2c3e50", linewidth = 0.5, na.rm = TRUE) +
  facet_wrap(~ station, ncol = 1) +
  scale_x_date(breaks = seq(as.Date("2024-01-01"), as.Date("2024-02-26"), by = "7 days"),
               labels = lab_day, expand = expansion(mult = 0.01)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Daily PM2.5 concentration, January and February 2024",
       subtitle = paste0("Shaded area: Valpara\u00edso megafire (",
                         date_span(FIRE_2024[1], FIRE_2024[2]), ")"),
       x = NULL, y = expression(PM[2.5]~(mu*g/m^3)),
       caption = wrap_caption(paste(
         "Gaps in the line are days without data.",
         "Source: National Air Quality Information System (SINCA). Validated daily records; if missing, preliminary and then non-validated records.",
         sep = "\n"), 10)) +
  theme_paper() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
save_paper_fig(fig2, "Figure_2", width = 10, height = 7)

# ==============================================================================
# FIGURES 3, S1 AND S2: OBSERVED AND EXPECTED WITHOUT THE MEGAFIRE
# ==============================================================================
# One panel per center and outcome, from 30 days before to 40 days after the
# megafire. 95% CI bands only in the effect period (days 0-30).

its_panel <- function(center, v, title = NULL) {
  d <- models[[center]][[v]]$data %>%
    filter(between(fecha, fecha_evento - 30, fecha_evento + 40)) %>%
    transmute(fecha, observed = as.numeric(.data[[v]]),
              fit = pred_obs, fit_lo = pred_obs_low, fit_hi = pred_obs_high,
              cf = pred_cf, cf_lo = pred_cf_low, cf_hi = pred_cf_high)
  win <- filter(d, between(fecha, fecha_evento, fecha_evento + POST_DAYS[2]))
  ggplot(d, aes(x = fecha)) +
    geom_point(aes(y = observed), alpha = 0.5, size = 0.9, na.rm = TRUE) +
    geom_ribbon(data = win, aes(ymin = fit_lo, ymax = fit_hi), fill = COL_FIT, alpha = 0.15) +
    geom_ribbon(data = win, aes(ymin = cf_lo, ymax = cf_hi), fill = COL_CF, alpha = 0.15) +
    geom_line(aes(y = fit), colour = COL_FIT, linewidth = 0.4) +
    geom_line(data = win, aes(y = cf), colour = COL_CF, linewidth = 0.4, linetype = "dashed") +
    geom_vline(xintercept = fecha_evento, linetype = "dotted") +
    scale_x_date(date_breaks = "1 month", labels = function(x) format(x, "%B")) +
    scale_y_continuous(labels = fmt_n) +
    labs(title = title, x = NULL, y = NULL) +
    theme_minimal() +
    theme(axis.text = element_text(size = 9, colour = "black"),
          plot.title = element_text(size = 9, face = "bold", hjust = 0.5),
          panel.grid.minor = element_blank())
}

# Row label: text rotated 90 degrees
row_label <- function(label) {
  ggplot() +
    annotate("text", x = 0, y = 0, label = label, angle = 90, size = 3, fontface = "bold") +
    theme_void()
}

CAPTION_ITS <- paste(
  "Points: observed daily counts. Solid blue line: model fit; dashed red line: expected without the megafire (counterfactual). Bands: 95% CI, only in the effect period (days 0\u201330). Dotted line: first day of the megafire (2 February 2024).",
  NOTE_MODEL_PAPER, NOTE_ABBR, sep = "\n")

# Figure 3: one column per region, one row per type of center
its_column <- function(centers, region, n_rows) {
  cells <- list()
  for (i in seq_len(n_rows)) {
    if (i <= length(centers)) {
      cells <- c(cells, list(row_label(centers[i]),
                             its_panel(centers[i], "total_consultas", if (i == 1) region)))
    } else {
      cells <- c(cells, list(plot_spacer(), plot_spacer()))
    }
  }
  wrap_plots(cells, ncol = 2, widths = c(0.07, 1))
}
fig3 <- wrap_plots(its_column(CENTERS[1:2], "Valpara\u00edso Region", 3),
                   its_column(CENTERS[3:5], "Metropolitan Region", 3), ncol = 2) +
  plot_annotation(title = "Total consultations: observed and expected without the megafire",
                  caption = wrap_caption(CAPTION_ITS, 11), theme = theme_paper())
save_paper_fig(fig3, "Figure_3", width = 11, height = 8)

# Figures S1 and S2: one row per center, one column per outcome
its_grid <- function(vars, title) {
  cells <- list()
  for (i in seq_along(CENTERS)) {
    cells <- c(cells, list(row_label(CENTERS[i])),
               map(vars, ~ its_panel(CENTERS[i], .x, if (i == 1) PAPER_OUTCOMES[[.x]])))
  }
  wrap_plots(cells, ncol = 3, widths = c(0.07, 1, 1)) +
    plot_annotation(title = title, caption = wrap_caption(CAPTION_ITS, 10), theme = theme_paper())
}
save_paper_fig(its_grid(c("consultas_adulto", "consultas_pediatrica"),
                        "Adult and pediatric consultations: observed and expected without the megafire"),
               "Figure_S1", width = 10, height = 12)
save_paper_fig(its_grid(c("diag_respiratorio", "diag_cardiovascular"),
                        "Respiratory and circulatory diagnoses: observed and expected without the megafire"),
               "Figure_S2", width = 10, height = 12)

# ==============================================================================
# FIGURE 4: RELATIVE IMPACTS BY TYPE OF CONSULTATION AND DIAGNOSIS
# ==============================================================================

f4 <- impacts %>%
  filter(outcome %in% names(SHORT_OUTCOMES)) %>%
  mutate(outcome_lbl = factor(PAPER_OUTCOMES[outcome], levels = PAPER_OUTCOMES[names(SHORT_OUTCOMES)]),
         center = factor(center, levels = rev(CENTERS)),
         signif = factor(rel_sig, levels = c(TRUE, FALSE)))
sig_labels <- c(`TRUE` = "95% CI excludes 0", `FALSE` = "95% CI includes 0")

fig4 <- ggplot(f4, aes(x = rel, y = center, colour = signif, fill = signif, shape = signif)) +
  geom_vline(xintercept = 0, linetype = "dotted", colour = "grey40") +
  geom_linerange(aes(xmin = rel_lo, xmax = rel_hi), linewidth = 0.6, lineend = "round") +
  geom_point(size = 2.6, stroke = 0.7) +
  facet_grid(term ~ outcome_lbl) +
  scale_colour_manual(values = c(`TRUE` = "black", `FALSE` = "grey55"), labels = sig_labels, name = NULL) +
  scale_fill_manual(values = c(`TRUE` = "black", `FALSE` = "white"), labels = sig_labels, name = NULL) +
  scale_shape_manual(values = c(`TRUE` = 21, `FALSE` = 21), labels = sig_labels, name = NULL) +
  scale_x_continuous(labels = function(x) paste0(fmt_num(x, 0), "%")) +
  labs(title = "Relative impact of the megafire by type of consultation and diagnosis",
       x = "Relative impact (%) with 95% CI", y = NULL,
       caption = wrap_caption(paste(NOTE_WINDOWS, NOTE_MODEL_PAPER, NOTE_ABBR, sep = "\n"), 12)) +
  theme_paper() +
  theme(panel.grid = element_blank(),
        panel.border = element_rect(colour = "grey70", fill = NA, linewidth = 0.3),
        legend.position = "bottom")
save_paper_fig(fig4, "Figure_4", width = 12, height = 6.5)

# ==============================================================================
# TABLE S1: DEMAND FOR CONSULTATIONS
# ==============================================================================
# Total, adult and pediatric: consultations after cleaning, by the age of the
# patient (03). Respiratory and circulatory: diagnoses of the daily series of
# the ITS (05). Daily medians over the days with records of each center.

daily_age <- as_tibble(paper_daily_age) %>% mutate(center = SERIES_TO_CENTER[as.character(series)])
diag_daily <- daily_long %>%
  filter(outcome %in% OUTCOMES_DIAG, !is.na(n)) %>%
  mutate(center = SERIES_TO_CENTER[series])

s1 <- map_dfr(CENTERS, function(ctr) {
  a <- filter(daily_age, center == ctr)
  r <- filter(diag_daily, center == ctr, outcome == "diag_respiratorio")$n
  c <- filter(diag_daily, center == ctr, outcome == "diag_cardiovascular")$n
  tibble(block = c("Total count", "Daily count, median (P25\u2013P75)"), center = ctr,
         total = c(fmt_n(sum(a$total)), fmt_med(a$total)),
         adult = c(fmt_n(sum(a$adult)), fmt_med(a$adult)),
         pediatric = c(fmt_n(sum(a$pediatric)), fmt_med(a$pediatric)),
         respiratory = c(fmt_n(sum(r)), fmt_med(r)),
         circulatory = c(fmt_n(sum(c)), fmt_med(c)))
}) %>% arrange(block != "Total count")

save_table(list(df = s1), TAB_DIR, "Table_S1",
           "Table S1. Demand for consultations according to region and type of center (full period).",
           c(NOTE_ABBR,
             "Total: consultations after data cleaning. Adult: 15 years or more; pediatric: 0\u201314 years (age of the patient).",
             "Respiratory (ICD-10 chapter X, J00\u2013J99) and circulatory (chapter IX, I00\u2013I99): diagnoses in the daily series analysed.",
             "Daily medians over the days with records of each center.",
             period_note(daily_age$fecha)),
           labels = c(block = "", center = "Region-Type of center", total = "Total", adult = "Adult",
                      pediatric = "Pediatric", respiratory = "Respiratory", circulatory = "Circulatory"),
           widths = c(1.5, 1.8, rep(1.35, 5)))

# ==============================================================================
# TABLE S2: CHARACTERISTICS OF THE CONSULTING GROUPS
# ==============================================================================

ch <- as_tibble(paper_chars) %>%
  mutate(center = factor(SERIES_TO_CENTER[as.character(series)], levels = CENTERS)) %>%
  arrange(center)
cell <- function(f) set_names(map_chr(seq_len(nrow(ch)), ~ f(ch[.x, ])), as.character(ch$center))

s2_rows <- list(
  c("Consultations", "Total, n",                 function(r) fmt_n(r$consultations)),
  c("Consultations", "Unique patients, n",       function(r) fmt_n(r$patients)),
  c("Age",           "Years, mean (SD)",         function(r) paste0(fmt_num(r$age_mean, 1), " (", fmt_num(r$age_sd, 1), ")")),
  c("Age",           "Pediatric (0\u201314 years), n (%)", function(r) fmt_np(r$pediatric, r$consultations)),
  c("Sex",           "Men, n (%)",               function(r) fmt_np(r$men, r$consultations)),
  c("Sex",           "Women, n (%)",             function(r) fmt_np(r$women, r$consultations)),
  c("Health insurance", "Public (FONASA), n (%)",  function(r) fmt_np(r$fonasa, r$consultations)),
  c("Health insurance", "Private (ISAPRE), n (%)", function(r) fmt_np(r$isapre, r$consultations)),
  c("Health insurance", "Other, n (%)",            function(r) fmt_np(r$ins_other, r$consultations)),
  c("Health insurance", "Missing, n (%)",          function(r) fmt_np(r$ins_missing, r$consultations))
)
s2 <- map_dfr(s2_rows, function(x) {
  bind_cols(tibble(variable = x[[1]], category = x[[2]]), as_tibble_row(cell(x[[3]])))
})

save_table(list(df = s2), TAB_DIR, "Table_S2",
           "Table S2. Characteristics of the consulting groups according to region and type of center.",
           c(NOTE_ABBR, "Unit: consultation (after data cleaning). %: share of the consultations of each center.",
             "Sex: consultations with other or missing sex are not shown.", period_note(daily_age$fecha)),
           labels = c(variable = "", category = "", set_names(CENTERS, CENTERS)),
           widths = c(1.3, 2.2, rep(1.35, 5)))

# ==============================================================================
# TABLE S3: IMPACTS ON TOTAL CONSULTATIONS
# ==============================================================================

tot <- impacts %>% filter(outcome == "total_consultas") %>% arrange(center, term)
w <- function(trm, col) tot[[col]][tot$term == trm]
s3_df <- tibble(region = REGION_OF(CENTERS), center = CENTERS,
                pulse_rel = fmt_rel(w("Pulse", "rel"), w("Pulse", "rel_lo"), w("Pulse", "rel_hi")),
                pulse_abs = fmt_abs(w("Pulse", "abs"), w("Pulse", "abs_lo"), w("Pulse", "abs_hi")),
                post_rel  = fmt_rel(w("Post", "rel"),  w("Post", "rel_lo"),  w("Post", "rel_hi")),
                post_abs  = fmt_abs(w("Post", "abs"),  w("Post", "abs_lo"),  w("Post", "abs_hi")))
s3_bold <- cbind(FALSE, FALSE, w("Pulse", "rel_sig"), w("Pulse", "abs_sig"),
                 w("Post", "rel_sig"), w("Post", "abs_sig"))

NOTE_IMPACTS <- c(
  "%: relative impact, 100 \u00d7 (exp(coefficient) \u2212 1), with 95% CI. n: absolute impact, cumulative difference between the fitted and the expected counts over the first 7 (Pulse) or 31 (Post) days, with 95% CI by parametric simulation (2,000 draws).",
  NOTE_WINDOWS, NOTE_MODEL_PAPER, NOTE_ABBR, "Bold: the 95% CI excludes 0.")

save_table(list(df = s3_df, bold = s3_bold), TAB_DIR, "Table_S3",
           "Table S3. Summary of relative and absolute impacts on total consultations by region and type of center.",
           NOTE_IMPACTS,
           labels = c(region = "Region", center = "Type of center",
                      pulse_rel = "% (95% CI)", pulse_abs = "n (95% CI)",
                      post_rel = "% (95% CI)", post_abs = "n (95% CI)"),
           spans = list(values = c("", "Pulse", "Post"), widths = c(2, 2, 2)),
           widths = c(1.5, 1.8, rep(1.55, 4)))

# ==============================================================================
# TABLES S4 AND S5: IMPACTS BY TYPE OF CONSULTATION AND DIAGNOSIS
# ==============================================================================

impact_table <- function(txt, sig) {
  d <- impacts %>%
    filter(outcome %in% names(SHORT_OUTCOMES)) %>%
    mutate(text = txt(.), sig = sig(.), outcome = factor(outcome, levels = names(SHORT_OUTCOMES))) %>%
    arrange(term, center, outcome)
  df <- d %>% select(term, center, outcome, text) %>%
    pivot_wider(names_from = outcome, values_from = text) %>%
    mutate(across(c(term, center), as.character))
  bold <- d %>% select(term, center, outcome, sig) %>%
    pivot_wider(names_from = outcome, values_from = sig)
  list(df = df, bold = cbind(FALSE, FALSE, as.matrix(bold[names(SHORT_OUTCOMES)])))
}

s4 <- impact_table(function(d) fmt_rel(d$rel, d$rel_lo, d$rel_hi), function(d) d$rel_sig)
save_table(s4, TAB_DIR, "Table_S4",
           "Table S4. Summary of relative impacts according to type of consultation (adult-pediatric) and clinical diagnosis (respiratory-circulatory).",
           c(NOTE_IMPACTS[-1], "Adult and pediatric consultations: consultations of adult and pediatric specialties. Respiratory and circulatory diagnoses: ICD-10 chapters X and IX."),
           labels = c(term = "", center = "Region-Type of center",
                      set_names(paste(SHORT_OUTCOMES, "% (95% CI)"), names(SHORT_OUTCOMES))),
           widths = c(0.7, 1.8, rep(1.6, 4)))

s5 <- impact_table(function(d) fmt_abs(d$abs, d$abs_lo, d$abs_hi), function(d) d$abs_sig)
save_table(s5, TAB_DIR, "Table_S5",
           "Table S5. Summary of absolute impacts according to type of consultation (adult-pediatric) and clinical diagnosis (respiratory-circulatory).",
           c(NOTE_IMPACTS[-1], "Adult and pediatric consultations: consultations of adult and pediatric specialties. Respiratory and circulatory diagnoses: ICD-10 chapters X and IX."),
           labels = c(term = "", center = "Region-Type of center",
                      set_names(paste(SHORT_OUTCOMES, "n (95% CI)"), names(SHORT_OUTCOMES))),
           widths = c(0.7, 1.8, rep(1.6, 4)))

# ==============================================================================
# TABLE S6: DAYS FILLED IN THE DAILY SERIES
# ==============================================================================

imp <- read_csv(file.path(DIR_TABLES, "07_imputation", "imputation_summary.csv"),
                show_col_types = FALSE) %>%
  mutate(center = factor(SERIES_TO_CENTER[series], levels = CENTERS)) %>%
  arrange(data, center)

sx <- imp %>%
  transmute(data, center = as.character(center), days = fmt_n(n_total),
            zero = paste0(fmt_n(n_structural_zero), " (", fmt_num(pct_structural_zero, 1), ")"),
            gam  = paste0(fmt_n(n_imputed_gam), " (", fmt_num(pct_imputed_gam, 1), ")"),
            total = paste0(fmt_n(n_filled_total), " (", fmt_num(pct_filled_total, 1), ")"))

save_table(list(df = sx), TAB_DIR, "Table_S6",
           "Table S6. Days with missing counts and how they were filled, by type of center and series.",
           c(NOTE_ABBR,
             "Structural zero: day without records on which the center does not open (hospital centers: Sundays and holidays; outpatient centers: holidays); filled with 0.",
             "Imputed: other days without records, imputed with a quasi-Poisson generalized additive model with trend and day of the week.",
             "Percentages over the days of the study period."),
           labels = c(data = "Series", center = "Region-Type of center", days = "Days, n",
                      zero = "Structural zero, n (%)", gam = "Imputed (GAM), n (%)",
                      total = "Total filled, n (%)"),
           widths = c(1.3, 1.8, rep(1.4, 4)))

save_all_tables(TAB_DIR, "paper_tables")