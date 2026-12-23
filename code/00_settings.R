# ==============================================================================
# 00_settings.R
# ==============================================================================
# Purpose:  packages, folders, event date, labels and the helper functions
#           shared by all scripts (number format, tables and figures). Every
#           script loads it with source("code/00_settings.R").
#
# Convention: labels and notes in the outputs are in English, with "," for
# thousands and "." for decimals. Accents in the code are written as Unicode
# escapes (\u00ed = í) so that the scripts work the same on any computer.
# ==============================================================================

# ==============================================================================
# PACKAGES
# ==============================================================================

# data.table is loaded first so that dplyr and lubridate functions with the
# same name (between, first, month, year...) take precedence. MASS, mgcv and
# sandwich are called with "::" (library(MASS) would mask dplyr::select).
library(data.table)
library(dplyr)
library(ggplot2)
library(lubridate)
library(purrr)
library(readr)
library(readxl)
library(scales)
library(stringr)
library(tidyr)
library(tibble)
library(flextable)
library(officer)
library(magrittr)

# English month and weekday names in dates (e.g. "2 Feb")
invisible(Sys.setlocale("LC_TIME", "C"))

# ==============================================================================
# FOLDERS
# ==============================================================================

DIR_RAW       <- "data/raw"
DIR_PROCESSED <- "data/processed"
DIR_OUTPUT    <- "data/output"
DIR_FIGURES   <- "results/figures"
DIR_TABLES    <- "results/tables"

walk(c(DIR_RAW, DIR_PROCESSED, DIR_OUTPUT, DIR_FIGURES, DIR_TABLES),
     ~ dir.create(.x, recursive = TRUE, showWarnings = FALSE))

# Each script writes its tables and figures to a subfolder named after it
# (e.g. results/tables/08_its/).
out_dir <- function(base, script) {
  d <- file.path(base, script)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

# ==============================================================================
# EVENT
# ==============================================================================

# First day of the Valparaíso megafire (day 0)
fecha_evento <- as.Date("2024-02-02")

# ITS windows (days from the event, both inclusive). They overlap: on days 0-6
# both indicators are 1.
PULSE_DAYS <- c(0, 6)
POST_DAYS  <- c(0, 30)

# ==============================================================================
# FACILITY GROUPS (SERIES)
# ==============================================================================
#   VR: Valparaíso Region (direct impact zone)
#   MR: Metropolitan Region, Santiago (smoke impact zone)
#   HC: hospital center; OMC: outpatient medical center. In Santiago, OMCs are
#   split by specialty mix: high complexity (>= 50% of consultations in medical
#   and surgical specialties) and standard (< 50%).
# Internal names: bupa = HC, inte = OMC (inte1 = high complexity, inte2 =
# standard).

SERIES_LABELS <- c(
  "VR-HC"           = "VR-HC",
  "VR-OMC"          = "VR-OMC",
  "MR-HC"           = "MR-HC",
  "MR-OMC-high"     = "MR-High-complexity OMC",
  "MR-OMC-standard" = "MR-Standard OMC"
)

# Facility label in the daily count files -> series. Valparaíso files name each
# facility (hospital center: "Clínica ..." or code "Clinica_01"; outpatient
# center: "IntegraMédica ..." or code "CentroMedico_01"). Santiago files name
# the group ("Grupo 1: ...", "Grupo 2: ...", "Grupo 3: ...").
classify_facility <- function(x, region) {
  if (region == "valpo") {
    case_when(str_detect(x, regex("^cl[i\u00ed]nica", ignore_case = TRUE))        ~ "VR-HC",
              str_detect(x, regex("integra|centromedico", ignore_case = TRUE)) ~ "VR-OMC")
  } else {
    case_when(str_detect(x, "^Grupo 1") ~ "MR-HC",
              str_detect(x, "^Grupo 2") ~ "MR-OMC-high",
              str_detect(x, "^Grupo 3") ~ "MR-OMC-standard")
  }
}

# Hospital centers are closed on Sundays and holidays; outpatient centers on
# holidays only
is_hospital <- function(serie) grepl("-HC$", serie)

# ==============================================================================
# OUTCOMES
# ==============================================================================

OUTCOME_LABELS <- c(
  total_consultas      = "Total consultations",
  consultas_adulto     = "Adult consultations",
  consultas_pediatrica = "Pediatric consultations",
  diag_respiratorio    = "Respiratory diagnoses",
  diag_cardiovascular  = "Cardiovascular diagnoses"
)
OUTCOMES_CONS <- c("total_consultas", "consultas_adulto", "consultas_pediatrica")
OUTCOMES_DIAG <- c("diag_respiratorio", "diag_cardiovascular")

COL_OUTCOME <- c(
  "Total consultations"      = "#7F7F7F",
  "Adult consultations"      = "#4D5B69",
  "Pediatric consultations"  = "#B9770E",
  "Respiratory diagnoses"    = "#2E86C1",
  "Cardiovascular diagnoses" = "#C0392B"
)

NOTE_OUTCOMES <- paste0(
  "Consultations: face-to-face scheduled outpatient consultations; adult and pediatric ",
  "consultations are those of adult and pediatric specialties. Diagnoses: respiratory ",
  "(ICD-10 chapter X) and circulatory (chapter IX) diagnoses; adult: 15 years or more, ",
  "pediatric: 0\u201314 years."
)
NOTE_SERIES <- paste0(
  "VR: Valpara\u00edso Region; MR: Metropolitan Region (Santiago); HC: hospital center; ",
  "OMC: outpatient medical center (high complexity: \u2265 50% of consultations in medical and ",
  "surgical specialties)."
)

# ==============================================================================
# NUMBER AND DATE FORMAT
# ==============================================================================

MINUS <- "\u2212"

fmt_num <- function(x, d = 1) {
  x <- round(x, d) + 0  # avoids "-0.0"
  out <- formatC(x, format = "f", digits = d, big.mark = ",")
  out[is.na(x)] <- "-"
  sub("^-(?=[0-9])", MINUS, out, perl = TRUE)
}
fmt_n <- function(x) fmt_num(round(x), 0)
pct_lbl <- function(x, d = 1) paste0(fmt_num(x, d), "%")

# Estimate with a CI that can be negative: "-16.1 (-26.8 to -3.7)"
fmt_ci <- function(est, lo, hi, d = 1) {
  paste0(fmt_num(est, d), " (", fmt_num(lo, d), " to ", fmt_num(hi, d), ")")
}

lab_day   <- function(d) paste(day(d), format(d, "%b"))
lab_month <- function(d) if_else(month(d) == 1, format(d, "%b %Y"), format(d, "%b"))
lab_date_long <- function(d) paste(day(d), format(d, "%B %Y"))
date_span <- function(from, to) {
  if (from == to) return(lab_date_long(from))
  if (year(from) != year(to)) return(paste(lab_date_long(from), "to", lab_date_long(to)))
  if (month(from) == month(to)) return(paste0(day(from), "\u2013", lab_date_long(to)))
  paste0(day(from), " ", format(from, "%B"), " to ", lab_date_long(to))
}

period_note <- function(dates) {
  paste0("Study period: ", date_span(min(dates), max(dates)), ".")
}

# Weekday labels: data use Spanish internal levels (Lun ... Dom)
DOW_ES <- c("Lun", "Mar", "Mi\u00e9", "Jue", "Vie", "S\u00e1b", "Dom")
DOW_EN <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
dow_en <- function(d) factor(DOW_EN[wday(d, week_start = 1)], levels = DOW_EN)

# ==============================================================================
# TABLES: CSV + WORD (common format of the CR2 wildfire-health repositories)
# ==============================================================================
# A table is a list with df (data frame of formatted text: first column =
# block, second = row label, the rest = values) and bold (logical matrix of
# the same size, TRUE = bold cell). save_table() writes the CSV (flat headers)
# and the Word version (title, header, notes), and keeps the Word table to put
# all the tables of a script in one document (save_all_tables()).

COL_HEADER_BG <- "#EEF1F4"
COL_RULE      <- "#9AA5B1"
SECTION_LANDSCAPE <- prop_section(page_size = page_size(orient = "landscape"))

docx_tables <- list()

blank_repeats <- function(x) if_else(x == lag(x, default = ""), "", x)

make_ft <- function(tab, title, notes, labels, spans = NULL, widths) {
  df <- tab$df
  ft <- flextable(df) %>%
    set_header_labels(values = as.list(labels))
  
  if (!is.null(spans)) {
    ft <- add_header_row(ft, values = spans$values, colwidths = spans$widths, top = TRUE)
  }
  
  ft <- ft %>%
    theme_booktabs() %>%
    merge_v(j = 1) %>%
    valign(j = 1, valign = "top", part = "body") %>%
    bold(j = 1, part = "body") %>%
    bold(part = "header") %>%
    bg(bg = COL_HEADER_BG, part = "header") %>%
    align(j = 3:ncol(df), align = "right", part = "body") %>%
    align(j = 3:ncol(df), align = "center", part = "header") %>%
    font(fontname = "Calibri", part = "all") %>%
    fontsize(size = 8.5, part = "all") %>%
    padding(padding.top = 1.5, padding.bottom = 1.5, padding.left = 3, padding.right = 3,
            part = "all")
  
  if (!is.null(spans)) {
    starts <- cumsum(spans$widths) - spans$widths + 1
    keep   <- spans$values != ""
    cols   <- unlist(map2(starts[keep], spans$widths[keep], ~ seq(.x, .x + .y - 1)))
    ft <- merge_h(ft, i = 1, part = "header") %>%
      hline(i = 1, j = cols, border = fp_border(color = COL_RULE, width = 0.75), part = "header")
  }
  
  # Bold cells (e.g. 95% CI that excludes the null value)
  if (!is.null(tab$bold)) {
    for (j in seq_len(ncol(df))) {
      i <- which(tab$bold[, j])
      if (length(i) > 0) ft <- bold(ft, i = i, j = j, part = "body")
    }
  }
  
  # Thin line between blocks of the first column
  block_end <- which(df[[1]] != lead(df[[1]]))
  if (length(block_end) > 0) {
    ft <- hline(ft, i = block_end, border = fp_border(color = "#C9D0D7", width = 0.5),
                part = "body")
  }
  
  ft <- ft %>%
    add_header_lines(values = title) %>%
    bg(i = 1, bg = "white", part = "header") %>%
    align(i = 1, align = "left", part = "header") %>%
    fontsize(i = 1, size = 10, part = "header") %>%
    hline_top(border = fp_border(width = 0), part = "header") %>%
    hline(i = 1, border = fp_border(color = "#33414E", width = 1.25), part = "header")
  
  if (length(notes) > 0) {
    ft <- add_footer_lines(ft, values = notes) %>%
      fontsize(size = 7.5, part = "footer") %>%
      italic(part = "footer") %>%
      color(color = "#4A5560", part = "footer")
  }
  
  ft %>%
    width(j = seq_len(ncol(df)), width = widths) %>%
    set_table_properties(layout = "fixed")
}

save_table <- function(tab, dir, name, title, notes, labels, spans = NULL, widths) {
  base <- file.path(dir, name)
  
  # CSV: flat headers ("Total consultations - Pulse (days 0-6)")
  csv_names <- unname(labels[names(tab$df)])
  if (!is.null(spans)) {
    span_of <- rep(spans$values, spans$widths)
    csv_names <- if_else(span_of == "", csv_names, paste(span_of, "-", csv_names))
  }
  tab$df %>%
    mutate(across(1, blank_repeats)) %>%
    set_names(csv_names) %>%
    write_excel_csv(paste0(base, ".csv"), na = "")
  
  ft <- make_ft(tab, title, notes, labels, spans, widths)
  save_as_docx(ft, path = paste0(base, ".docx"), pr_section = SECTION_LANDSCAPE)
  docx_tables[[name]] <<- ft
  message("Saved: ", base, " (.csv and .docx)")
}

# All the tables of a script in one Word document
save_all_tables <- function(dir, name) {
  if (length(docx_tables) == 0) return(invisible())
  doc <- read_docx()
  for (nm in names(docx_tables)) {
    doc <- body_add_flextable(doc, docx_tables[[nm]]) %>% body_add_par("")
  }
  doc <- body_set_default_section(doc, SECTION_LANDSCAPE)
  print(doc, target = file.path(dir, paste0(name, ".docx")))
  docx_tables <<- list()
}

# ==============================================================================
# FIGURES: common style of the CR2 wildfire-health repositories
# ==============================================================================

FIG_DPI <- 400

theme_cr2 <- function(base_size = 10) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      plot.title    = element_text(face = "bold", size = base_size + 2),
      plot.subtitle = element_text(color = "grey30", margin = margin(b = 8)),
      plot.caption  = element_text(color = "grey40", hjust = 0, size = base_size - 2,
                                   margin = margin(t = 8)),
      strip.text       = element_text(face = "bold", size = base_size - 0.5,
                                      margin = margin(4, 4, 4, 4)),
      strip.background = element_rect(fill = "grey92", color = NA),
      panel.border     = element_rect(fill = NA, color = "grey80", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      panel.spacing    = unit(0.8, "lines"),
      legend.position  = "bottom",
      legend.key.width = unit(1.4, "lines"),
      plot.margin      = margin(10, 12, 10, 10)
    )
}

# Saves a PNG and wraps the caption lines to the width of the figure
save_fig <- function(p, dir, name, width, height) {
  if (!is.null(p$labels$caption)) {
    lines <- str_split(p$labels$caption, "\n")[[1]]
    p$labels$caption <- paste(str_wrap(lines, width = round(width * 17)), collapse = "\n")
  }
  path <- file.path(dir, paste0(name, ".png"))
  ggsave(path, p, width = width, height = height, dpi = FIG_DPI, bg = "white")
  message("Saved: ", path)
}

# One panel per outcome (rows) and facility group (columns), each with its own
# y axis: the facility groups differ a lot in size (from tens to thousands of
# consultations per day), so a common axis per row would flatten the small
# ones. The strip shows the outcome and the facility group.
facet_outcome_series <- function(ncol = length(SERIES_LABELS)) {
  facet_wrap(vars(col, series), scales = "free_y", ncol = ncol,
             labeller = function(l) list(paste0(l$series, "\n", l$col)))
}

# Date axis of the whole period: one break per year
year_breaks <- function(l) seq(floor_date(l[1], "year"), l[2], by = "1 year")

# Vertical line on the first day of the megafire
event_line <- function() {
  geom_vline(xintercept = fecha_evento, linetype = "dashed", color = "grey25", linewidth = 0.35)
}
CAPTION_EVENT <- paste0("Dashed vertical line: first day of the megafire (",
                        lab_date_long(fecha_evento), ").")
