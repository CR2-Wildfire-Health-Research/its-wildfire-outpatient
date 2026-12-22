# ==============================================================================
# 06_descriptive-counts.R
# ==============================================================================
# Purpose:  descriptive tables and figures of the daily series of each
#           facility group and outcome, including the time windows around
#           the event (fecha_evento = day 0). Uses the observed counts on the
#           days each facility opens, before imputation.
# Requires: 00_settings.R and 05_prepare-series.R
# Inputs:   data/processed/05_series.RData
# Outputs:  results/tables/06_descriptive-counts/   T1-T3 (.csv and .docx) and a
#                                             .docx with all the tables
#           results/figures/06_descriptive-counts/  F1-F5 (one version for
#                                             consultations and one for
#                                             diagnoses) and F6-F9
# ==============================================================================

source("code/00_settings.R")
load(file.path(DIR_PROCESSED, "05_series.RData"))

TAB_DIR <- out_dir(DIR_TABLES,  "06_descriptive-counts")
FIG_DIR <- out_dir(DIR_FIGURES, "06_descriptive-counts")

# ==============================================================================
# PARAMETERS
# ==============================================================================

ZOOM_BEFORE <- 30 # days before the event in F2
ZOOM_AFTER  <- 40 # days after the event in F2

# Windows: from / to, in days relative to the event
WINDOWS <- tribble(
  ~window,  ~from, ~to, ~moment,
  "pre30",    -30,  -1, "before",
  "pre7",      -7,  -1, "before",
  "day0",       0,   0, "after",
  "post7",      0,   6, "after",
  "post31",     0,  30, "after"
)
LBL_WINDOW_SHORT <- c(pre30 = "30 days before", pre7 = "7 days before", day0 = "Day 0",
                      post7 = "Days 0\u20136", post31 = "Days 0\u201330")
WINDOW_ALPHA <- c(day0 = 1, post7 = 0.75, post31 = 0.5)

# ==============================================================================
# DATA
# ==============================================================================

# Operational days only; n = NA on operational days without data
daily <- daily_long %>%
  filter(operational) %>%
  mutate(series  = factor(SERIES_LABELS[series], levels = SERIES_LABELS),
         col     = factor(OUTCOME_LABELS[outcome], levels = OUTCOME_LABELS),
         rel_day = as.integer(fecha - fecha_evento))

window_lbl <- function(w) {
  r <- WINDOWS[WINDOWS$window == w, ]
  paste0(LBL_WINDOW_SHORT[[w]], " (", date_span(fecha_evento + r$from, fecha_evento + r$to), ")")
}

NOTE_DAYS <- paste0(
  "Days on which each facility opens: hospital centers (HC) exclude Sundays and holidays; ",
  "outpatient medical centers (OMC) exclude holidays. Observed counts, before imputation."
)

col_labels <- function(outcomes) setNames(unname(OUTCOME_LABELS[outcomes]), outcomes)

# Wide table from long format: block (col 1), row (col 2), outcome columns
to_wide <- function(long, first, second) {
  rows <- long %>% distinct(block, row)
  df <- long %>%
    select(block, row, outcome, value) %>%
    pivot_wider(names_from = outcome, values_from = value, values_fill = "-")
  df <- rows %>% left_join(df, by = c("block", "row")) %>%
    select(block, row, any_of(names(OUTCOME_LABELS)))
  list(df = df, first = first, second = second)
}

save_wide <- function(w, name, title, notes, widths_first) {
  outs <- names(w$df)[-(1:2)]
  save_table(list(df = w$df), TAB_DIR, name, title, c(notes, period_note(daily$fecha)),
             labels = c(block = w$first, row = w$second, col_labels(outs)),
             widths = c(widths_first, rep(1.35, length(outs))))
}

# ==============================================================================
# T1: SUMMARY OF THE DAILY SERIES
# ==============================================================================

T1_STATS <- c(total = "Total", mean_sd = "Daily mean (SD)", median_iqr = "Median [IQR]",
              min_max = "Minimum\u2013maximum", days = "Days with data",
              pct = "% of total consultations")

totals <- daily %>%
  filter(outcome == "total_consultas") %>%
  select(series, fecha, tot_cons = n)

t1 <- daily %>%
  left_join(totals, by = c("series", "fecha")) %>%
  group_by(series, outcome) %>%
  summarise(
    total      = fmt_n(sum(n, na.rm = TRUE)),
    mean_sd    = paste0(fmt_num(mean(n, na.rm = TRUE)), " (", fmt_num(sd(n, na.rm = TRUE)), ")"),
    median_iqr = paste0(fmt_num(median(n, na.rm = TRUE), 0), " [",
                        fmt_num(quantile(n, 0.25, na.rm = TRUE), 0), "\u2013",
                        fmt_num(quantile(n, 0.75, na.rm = TRUE), 0), "]"),
    min_max    = paste0(fmt_n(min(n, na.rm = TRUE)), "\u2013", fmt_n(max(n, na.rm = TRUE))),
    days       = fmt_n(sum(!is.na(n))),
    pct        = if (dplyr::first(outcome) == "total_consultas") "-" else
      pct_lbl(100 * sum(n[!is.na(tot_cons)], na.rm = TRUE) /
                sum(tot_cons[!is.na(n)], na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  pivot_longer(-c(series, outcome), names_to = "stat", values_to = "value") %>%
  mutate(stat = factor(T1_STATS[stat], levels = T1_STATS)) %>%
  arrange(series, stat) %>%
  transmute(block = as.character(series), row = as.character(stat), outcome, value) %>%
  to_wide("Facility group", "Statistic")

save_wide(t1, "counts_T1_series_summary",
          "Table 1. Summary of the daily series, by facility group and outcome.",
          c(NOTE_DAYS, NOTE_OUTCOMES,
            paste0("SD: standard deviation; IQR: interquartile range. % of total consultations: ",
                   "total of the outcome / total consultations of the same facility group, on ",
                   "days with data for both."),
            NOTE_SERIES),
          c(1.8, 1.7))

# ==============================================================================
# T2: COUNTS BY TIME WINDOW AROUND THE EVENT
# ==============================================================================

window_stats <- WINDOWS %>%
  mutate(data = map2(from, to, ~ daily %>% filter(between(rel_day, .x, .y)))) %>%
  unnest(data) %>%
  group_by(window, moment, series, outcome, col) %>%
  summarise(total = sum(n, na.rm = TRUE), days = sum(!is.na(n)), .groups = "drop") %>%
  mutate(mean = total / days,
         lo   = replace_na(qchisq(0.025, 2 * total) / 2 / days, 0),
         hi   = qchisq(0.975, 2 * (total + 1)) / 2 / days,
         window = factor(window, levels = WINDOWS$window),
         window_lbl_short = factor(LBL_WINDOW_SHORT[as.character(window)],
                                   levels = LBL_WINDOW_SHORT))

t2 <- window_stats %>%
  arrange(series, window) %>%
  transmute(block = as.character(series),
            row   = map_chr(as.character(window), window_lbl),
            outcome,
            value = paste0(fmt_num(mean), " (", fmt_n(total), ")")) %>%
  to_wide("Facility group", "Window")

save_wide(t2, "counts_T2_event_windows",
          "Table 2. Daily counts by time window around the megafire, by facility group and outcome.",
          c(NOTE_DAYS, NOTE_OUTCOMES,
            paste0("Cell: daily mean (total of the window), over the days with data. Day 0: ",
                   lab_date_long(fecha_evento), ". Days 0\u20136 and 0\u201330 are the pulse and post ",
                   "windows of the ITS models."),
            NOTE_SERIES),
          c(1.8, 2.6))

# ==============================================================================
# T3: DAY OF THE WEEK
# ==============================================================================

t3 <- daily %>%
  filter(!is.na(n)) %>%
  mutate(dow = dow_en(fecha)) %>%
  group_by(series, dow, outcome) %>%
  summarise(value = paste0(fmt_num(mean(n)), " (", fmt_num(sd(n)), ")"), .groups = "drop") %>%
  arrange(series, dow) %>%
  transmute(block = as.character(series), row = as.character(dow), outcome, value) %>%
  to_wide("Facility group", "Day of the week")

save_wide(t3, "counts_T3_day_of_week",
          "Table 3. Daily counts by day of the week, by facility group and outcome.",
          c(NOTE_DAYS, NOTE_OUTCOMES,
            paste0("Cell: daily mean (SD) over the whole period. Day 0 (",
                   lab_date_long(fecha_evento), ") was a ", as.character(dow_en(fecha_evento)), "."),
            NOTE_SERIES),
          c(1.8, 1.4))

save_all_tables(TAB_DIR, "counts_tables")

# ==============================================================================
# FIGURES
# ==============================================================================

# Centred 7-day moving average over the days with data
roll7 <- function(x) {
  s <- stats::filter(replace_na(x, 0), rep(1, 7), sides = 2)
  k <- stats::filter(as.numeric(!is.na(x)), rep(1, 7), sides = 2)
  out <- as.numeric(s / k)
  out[!is.finite(out)] <- NA
  out
}

# Complete daily calendar (non-operational days = NA) for the moving average
daily_cal <- daily %>%
  select(series, outcome, col, fecha, n) %>%
  group_by(series, outcome, col) %>%
  complete(fecha = seq(min(fecha), max(fecha), by = "day")) %>%
  arrange(fecha, .by_group = TRUE) %>%
  mutate(n_ma7 = roll7(n)) %>%
  ungroup()

# Axis breaks in January and July
half_years <- function(l) seq(floor_date(l[1], "year"), l[2], by = "6 months")

fig_caption <- function(...) {
  paste(c(..., NOTE_DAYS, paste0("Unit: day. ", period_note(daily$fecha))), collapse = "\n")
}

FIG_SETS <- list(
  consultations = list(outcomes = OUTCOMES_CONS, unit = "Consultations", height = 8),
  diagnoses     = list(outcomes = OUTCOMES_DIAG, unit = "Diagnoses",     height = 6)
)

build_figures <- function(set_name) {
  
  set <- FIG_SETS[[set_name]]
  sfx <- function(n, name) paste0("counts_", n, "_", set_name, "_", name)
  ylab <- paste(set$unit, "per day")
  subtitle <- "Valpara\u00edso Region (VR) and Metropolitan Region (MR)"
  
  d <- daily_cal %>% filter(outcome %in% set$outcomes) %>% mutate(col = droplevels(col))
  
  series_plot <- function(df, title, cap, zoom = FALSE) {
    p <- ggplot(df, aes(x = fecha)) + event_line()
    if (zoom) {
      p <- p +
        geom_line(aes(y = n, color = col), linewidth = 0.4, alpha = 0.6, na.rm = TRUE) +
        geom_point(aes(y = n, color = col), size = 0.8, na.rm = TRUE) +
        geom_line(aes(y = n_ma7, color = col), linewidth = 0.9, na.rm = TRUE)
    } else {
      p <- p +
        geom_point(aes(y = n, color = col), size = 0.25, alpha = 0.25, na.rm = TRUE) +
        geom_line(aes(y = n_ma7, color = col), linewidth = 0.5, na.rm = TRUE)
    }
    p +
      facet_outcome_series() +
      scale_color_manual(values = COL_OUTCOME, guide = "none") +
      scale_x_date(labels = if (zoom) lab_day else function(d) format(d, "%Y"),
                   breaks = if (zoom) breaks_width("3 weeks") else year_breaks,
                   expand = expansion(mult = 0.01)) +
      scale_y_continuous(labels = label_comma(), limits = c(0, NA)) +
      labs(title = title, subtitle = subtitle, x = NULL, y = ylab, caption = cap) +
      theme_cr2()
  }
  
  # --- F1: full daily series --------------------------------------------------
  p1 <- series_plot(d, paste("Daily", tolower(set$unit)),
                    fig_caption("Points: daily counts; line: centred 7-day moving average.",
                                CAPTION_EVENT))
  save_fig(p1, FIG_DIR, sfx("F1", "daily_series"), width = 14, height = set$height)
  
  # --- F2: zoom around the event ----------------------------------------------
  zoom_from <- fecha_evento - ZOOM_BEFORE
  zoom_to   <- fecha_evento + ZOOM_AFTER
  p2 <- series_plot(d %>% filter(between(fecha, zoom_from, zoom_to)),
                    paste("Daily", tolower(set$unit), "around the megafire"),
                    fig_caption(paste0("Zoom: ", ZOOM_BEFORE, " days before to ", ZOOM_AFTER,
                                       " days after the event (", date_span(zoom_from, zoom_to), ")."),
                                paste0("Points and thin line: daily counts; thick line: centred ",
                                       "7-day moving average."),
                                CAPTION_EVENT),
                    zoom = TRUE)
  save_fig(p2, FIG_DIR, sfx("F2", "daily_series_zoom"), width = 14, height = set$height)
  
  # --- F3: daily mean by window -----------------------------------------------
  w3 <- window_stats %>%
    filter(outcome %in% set$outcomes) %>%
    mutate(col = droplevels(col),
           alpha_key = unname(WINDOW_ALPHA[as.character(window)]))
  
  p3 <- ggplot(w3, aes(x = window_lbl_short, y = mean)) +
    geom_col(data = filter(w3, moment == "before"), fill = "white", color = "grey45",
             width = 0.7, linewidth = 0.4) +
    geom_col(data = filter(w3, moment != "before"), aes(fill = col, alpha = alpha_key),
             width = 0.7, show.legend = FALSE) +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.18, linewidth = 0.35, color = "grey20") +
    geom_text(aes(y = hi, label = fmt_num(mean)), vjust = -0.5, size = 2.3, color = "grey20") +
    facet_outcome_series() +
    scale_fill_manual(values = COL_OUTCOME) +
    scale_alpha_identity() +
    scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.18))) +
    labs(title = paste("Mean daily", tolower(set$unit), "by time window"), subtitle = subtitle,
         x = NULL, y = paste(ylab, "(mean)"),
         caption = fig_caption(
           paste0("White bars: windows before the event; coloured bars: day 0 and windows from the ",
                  "event (stronger colour on day 0, lighter on days 0\u20136 and 0\u201330)."),
           paste0("Error bars: exact Poisson 95% CI of the daily mean. Day 0 (",
                  lab_date_long(fecha_evento), ") is a single day, so its interval is wide."))) +
    theme_cr2() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1), panel.grid.major.x = element_blank())
  save_fig(p3, FIG_DIR, sfx("F3", "event_windows"), width = 14, height = set$height + 1)
  
  # --- F4: day of the week ----------------------------------------------------
  dow <- d %>%
    filter(!is.na(n)) %>%
    mutate(dow = dow_en(fecha)) %>%
    group_by(series, col, dow) %>%
    summarise(mean = mean(n), sd = sd(n), k = n(), .groups = "drop") %>%
    mutate(lo = pmax(mean - 1.96 * sd / sqrt(k), 0), hi = mean + 1.96 * sd / sqrt(k))
  
  p4 <- ggplot(dow, aes(x = dow, y = mean, color = col, group = col)) +
    geom_line(linewidth = 0.5) +
    geom_pointrange(aes(ymin = lo, ymax = hi), size = 0.2, linewidth = 0.4) +
    facet_outcome_series() +
    scale_color_manual(values = COL_OUTCOME, guide = "none") +
    scale_x_discrete(labels = function(x) substr(x, 1, 3)) +
    scale_y_continuous(labels = label_comma()) +
    labs(title = paste("Mean daily", tolower(set$unit), "by day of the week"), subtitle = subtitle,
         x = NULL, y = paste(ylab, "(mean)"),
         caption = fig_caption(paste0("Point: mean over the whole period; vertical line: 95% CI. ",
                                      "Day 0 (", lab_date_long(fecha_evento), ") was a ",
                                      as.character(dow_en(fecha_evento)), "."))) +
    theme_cr2()
  save_fig(p4, FIG_DIR, sfx("F4", "day_of_week"), width = 14, height = set$height)
  
  # --- F5: daily mean by month (trend and seasonality) ------------------------
  mon <- d %>%
    mutate(month = floor_date(fecha, "month")) %>%
    group_by(series, col, month) %>%
    summarise(total = sum(n, na.rm = TRUE), days = sum(!is.na(n)), .groups = "drop") %>%
    filter(days > 0) %>%
    mutate(mean = total / days,
           lo   = replace_na(qchisq(0.025, 2 * total) / 2 / days, 0),
           hi   = qchisq(0.975, 2 * (total + 1)) / 2 / days)
  
  p5 <- ggplot(mon, aes(x = month, y = mean, color = col, fill = col)) +
    event_line() +
    geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, color = NA) +
    geom_line(linewidth = 0.6) +
    geom_point(size = 1.1) +
    facet_outcome_series() +
    scale_color_manual(values = COL_OUTCOME, guide = "none") +
    scale_fill_manual(values = COL_OUTCOME, guide = "none") +
    scale_x_date(labels = function(d) format(d, "%Y"), breaks = year_breaks,
                 expand = expansion(mult = 0.02)) +
    scale_y_continuous(labels = label_comma(), limits = c(0, NA),
                       expand = expansion(mult = c(0, 0.08))) +
    labs(title = paste("Mean daily", tolower(set$unit), "by month"), subtitle = subtitle,
         x = NULL, y = paste(ylab, "(monthly mean)"),
         caption = fig_caption(paste0("Point: mean daily count of the month; band: exact Poisson ",
                                      "95% CI. ", CAPTION_EVENT))) +
    theme_cr2()
  save_fig(p5, FIG_DIR, sfx("F5", "monthly"), width = 14, height = set$height)
}

walk(names(FIG_SETS), build_figures)

# ==============================================================================
# FIGURES OF THE WHOLE PERIOD: DISTRIBUTIONS, YEARS, SPECIALTIES AND AGE
# ==============================================================================

subtitle_all <- "Valpara\u00edso Region (VR) and Metropolitan Region (MR)"
MONTH_LV <- month.abb

# --- F6: distribution of daily counts by year (box plots) ---------------------
f6 <- daily %>%
  filter(!is.na(n)) %>%
  mutate(year = factor(year(fecha)))

p6 <- ggplot(f6, aes(x = year, y = n, fill = col, color = col)) +
  geom_boxplot(alpha = 0.25, outlier.size = 0.4, linewidth = 0.4) +
  facet_outcome_series() +
  scale_fill_manual(values = COL_OUTCOME, guide = "none") +
  scale_color_manual(values = COL_OUTCOME, guide = "none") +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Distribution of daily counts by year", subtitle = subtitle_all,
       x = NULL, y = "Count per day",
       caption = fig_caption(paste0("Box: interquartile range; line: median; whiskers: 1.5 \u00d7 IQR; ",
                                    "points: days beyond the whiskers. 2025: January and February only."))) +
  theme_cr2()
save_fig(p6, FIG_DIR, "counts_F6_yearly_distribution", width = 14, height = 12)

# --- F7: 2023 and 2024 by calendar month (box plots) --------------------------
f7 <- daily %>%
  filter(!is.na(n), year(fecha) %in% c(2023, 2024), outcome %in% OUTCOMES_CONS) %>%
  mutate(month = factor(format(fecha, "%b"), levels = MONTH_LV),
         year  = factor(year(fecha)),
         col   = droplevels(col))

p7 <- ggplot(f7, aes(x = month, y = n, fill = year)) +
  geom_boxplot(alpha = 0.7, outlier.size = 0.3, linewidth = 0.3,
               position = position_dodge2(preserve = "single")) +
  facet_outcome_series() +
  scale_fill_manual(values = c("2023" = "#9AA5B1", "2024" = "#F6B26B"), name = NULL) +
  scale_x_discrete(labels = function(x) substr(x, 1, 1)) +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Daily consultations by month, 2023 and 2024", subtitle = subtitle_all,
       x = NULL, y = "Consultations per day",
       caption = fig_caption("Box: interquartile range; line: median. The megafire started on 2 February 2024.")) +
  theme_cr2()
save_fig(p7, FIG_DIR, "counts_F7_month_2023_2024", width = 14, height = 8)

# --- F8 and F9: monthly mean by specialty group and by age group --------------
operational_days <- daily_long %>% distinct(series, fecha, operational)

monthly_detail <- function(d) {
  d %>%
    inner_join(operational_days, by = c("series", "fecha")) %>%
    filter(operational, !is.na(n)) %>%
    mutate(series = factor(SERIES_LABELS[series], levels = SERIES_LABELS),
           month  = floor_date(fecha, "month")) %>%
    group_by(series, detail, month) %>%
    summarise(mean = mean(n), .groups = "drop")
}

detail_plot <- function(d, title, ylab, colors, cap) {
  ggplot(d, aes(x = month, y = mean, color = detail)) +
    event_line() +
    geom_line(linewidth = 0.6) +
    geom_point(size = 0.9) +
    facet_wrap(~ series, scales = "free_y", ncol = 3) +
    scale_color_manual(values = colors, name = NULL) +
    scale_x_date(labels = lab_month, breaks = half_years, expand = expansion(mult = 0.02)) +
    scale_y_continuous(labels = label_comma(), limits = c(0, NA)) +
    guides(color = guide_legend(nrow = 2)) +
    labs(title = title, subtitle = subtitle_all, x = NULL, y = ylab, caption = fig_caption(cap)) +
    theme_cr2()
}

COL_SPECIALTY <- setNames(c("#1F4E79", "#2E86C1", "#85C1E9", "#AEB6BF",
                            "#7E5109", "#B9770E", "#F0B27A", "#E5E7E9"), SPECIALTY_COLS)
p8 <- detail_plot(monthly_detail(daily_specialty),
                  "Mean daily consultations by specialty group and month",
                  "Consultations per day (monthly mean)", COL_SPECIALTY,
                  paste0("Point: mean daily consultations of the month in each specialty group. ",
                         CAPTION_EVENT))
save_fig(p8, FIG_DIR, "counts_F8_specialty_monthly", width = 14, height = 8)

COL_DIAG_AGE <- setNames(c("#2E86C1", "#85C1E9", "#C0392B", "#F1948A"), DIAG_AGE_COLS)
p9 <- detail_plot(monthly_detail(daily_diag_age),
                  "Mean daily respiratory and cardiovascular diagnoses by age group and month",
                  "Diagnoses per day (monthly mean)", COL_DIAG_AGE,
                  paste0("Point: mean daily consultations with the diagnosis in the month. ",
                         CAPTION_EVENT))
save_fig(p9, FIG_DIR, "counts_F9_diagnoses_age_monthly", width = 14, height = 8)
