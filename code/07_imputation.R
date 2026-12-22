# ==============================================================================
# 07_imputation.R
# ==============================================================================
# Purpose:  handles missing days in each series:
#           1. structural zeros: missing values on non-operational days are set
#              to 0 (HC: Sundays and holidays; OMC: holidays);
#           2. the remaining missing values are imputed with a quasi-Poisson
#              GAM (smooth time trend and random effect of weekday);
#           3. non-operational days are removed before modelling.
# Requires: 00_settings.R, functions/data_prep.R and 05_prepare-series.R
# Inputs:   data/processed/05_series.RData
# Outputs:  data/processed/07_data_imputed.RData
#           results/tables/07_imputation/
#             missing_T1_missing_days (.csv and .docx)   formatted table
#             imputation_summary.csv                     numeric version
# ==============================================================================

source("code/00_settings.R")
source("code/functions/data_prep.R")
load(file.path(DIR_PROCESSED, "05_series.RData"))

TAB_DIR <- out_dir(DIR_TABLES, "07_imputation")

# ==============================================================================
# MISSING VALUES BEFORE ANY FILLING
# ==============================================================================

contar_na <- function(df, cols) {
  df %>% filter(if_any(all_of(cols), is.na)) %>% nrow()
}

n_total_valpo_cons_bupa <- nrow(valpo_cons_bupa)
n_total_stgo_cons_bupa  <- nrow(stgo_cons_bupa)
n_total_valpo_cons_inte <- nrow(valpo_cons_inte)
n_total_stgo_cons_inte1 <- nrow(stgo_cons_inte1)
n_total_stgo_cons_inte2 <- nrow(stgo_cons_inte2)
n_total_valpo_diag_bupa <- nrow(valpo_diag_bupa)
n_total_stgo_diag_bupa  <- nrow(stgo_diag_bupa)
n_total_valpo_diag_inte <- nrow(valpo_diag_inte)
n_total_stgo_diag_inte1 <- nrow(stgo_diag_inte1)
n_total_stgo_diag_inte2 <- nrow(stgo_diag_inte2)

na_raw_valpo_cons_bupa <- contar_na(valpo_cons_bupa, cols_cons)
na_raw_stgo_cons_bupa  <- contar_na(stgo_cons_bupa,  cols_cons)
na_raw_valpo_cons_inte <- contar_na(valpo_cons_inte, cols_cons)
na_raw_stgo_cons_inte1 <- contar_na(stgo_cons_inte1, cols_cons)
na_raw_stgo_cons_inte2 <- contar_na(stgo_cons_inte2, cols_cons)
na_raw_valpo_diag_bupa <- contar_na(valpo_diag_bupa, cols_diag)
na_raw_stgo_diag_bupa  <- contar_na(stgo_diag_bupa,  cols_diag)
na_raw_valpo_diag_inte <- contar_na(valpo_diag_inte, cols_diag)
na_raw_stgo_diag_inte1 <- contar_na(stgo_diag_inte1, cols_diag)
na_raw_stgo_diag_inte2 <- contar_na(stgo_diag_inte2, cols_diag)

# ==============================================================================
# STRUCTURAL ZEROS ON NON-OPERATIONAL DAYS
# ------------------------------------------------------------------------------
# HC: Sundays and holidays are non-operational, so missing values are set to 0.
# OMC: only holidays are non-operational (OMCs open on Sundays).
# ==============================================================================

valpo_cons_bupa <- valpo_cons_bupa %>% rellenar_domingo_feriado(cols_cons)
valpo_diag_bupa <- valpo_diag_bupa %>% rellenar_domingo_feriado(cols_diag)
stgo_cons_bupa  <- stgo_cons_bupa  %>% rellenar_domingo_feriado(cols_cons)
stgo_diag_bupa  <- stgo_diag_bupa  %>% rellenar_domingo_feriado(cols_diag)

valpo_cons_inte <- valpo_cons_inte %>% rellenar_solo_feriados(cols_cons)
valpo_diag_inte <- valpo_diag_inte %>% rellenar_solo_feriados(cols_diag)
stgo_cons_inte1 <- stgo_cons_inte1 %>% rellenar_solo_feriados(cols_cons)
stgo_cons_inte2 <- stgo_cons_inte2 %>% rellenar_solo_feriados(cols_cons)
stgo_diag_inte1 <- stgo_diag_inte1 %>% rellenar_solo_feriados(cols_diag)
stgo_diag_inte2 <- stgo_diag_inte2 %>% rellenar_solo_feriados(cols_diag)

# ==============================================================================
# MISSING VALUES LEFT FOR THE GAM (AFTER STRUCTURAL ZEROS)
# ==============================================================================

na_pre_valpo_cons_bupa <- valpo_cons_bupa %>% filter(if_any(all_of(cols_cons), is.na))
na_pre_stgo_cons_bupa  <- stgo_cons_bupa  %>% filter(if_any(all_of(cols_cons), is.na))
na_pre_valpo_cons_inte <- valpo_cons_inte %>% filter(if_any(all_of(cols_cons), is.na))
na_pre_stgo_cons_inte1 <- stgo_cons_inte1 %>% filter(if_any(all_of(cols_cons), is.na))
na_pre_stgo_cons_inte2 <- stgo_cons_inte2 %>% filter(if_any(all_of(cols_cons), is.na))

na_pre_valpo_diag_bupa <- valpo_diag_bupa %>% filter(if_any(all_of(cols_diag), is.na))
na_pre_stgo_diag_bupa  <- stgo_diag_bupa  %>% filter(if_any(all_of(cols_diag), is.na))
na_pre_valpo_diag_inte <- valpo_diag_inte %>% filter(if_any(all_of(cols_diag), is.na))
na_pre_stgo_diag_inte1 <- stgo_diag_inte1 %>% filter(if_any(all_of(cols_diag), is.na))
na_pre_stgo_diag_inte2 <- stgo_diag_inte2 %>% filter(if_any(all_of(cols_diag), is.na))

# ==============================================================================
# GAM IMPUTATION
# ==============================================================================

valpo_cons_bupa <- imputar_gam(valpo_cons_bupa, vars_conteo = cols_cons)
stgo_cons_bupa  <- imputar_gam(stgo_cons_bupa,  vars_conteo = cols_cons)

valpo_diag_bupa <- imputar_gam(valpo_diag_bupa, vars_conteo = cols_diag)
stgo_diag_bupa  <- imputar_gam(stgo_diag_bupa,  vars_conteo = cols_diag)

valpo_cons_inte <- imputar_gam(valpo_cons_inte, vars_conteo = cols_cons)
stgo_cons_inte1 <- imputar_gam(stgo_cons_inte1, vars_conteo = cols_cons)
stgo_cons_inte2 <- imputar_gam(stgo_cons_inte2, vars_conteo = cols_cons)

valpo_diag_inte <- imputar_gam(valpo_diag_inte, vars_conteo = cols_diag)
stgo_diag_inte1 <- imputar_gam(stgo_diag_inte1, vars_conteo = cols_diag)
stgo_diag_inte2 <- imputar_gam(stgo_diag_inte2, vars_conteo = cols_diag)

# ==============================================================================
# MISSING VALUES AFTER THE GAM (SHOULD BE NONE)
# ==============================================================================

na_post_valpo_cons_bupa <- valpo_cons_bupa %>% filter(if_any(all_of(cols_cons), is.na))
na_post_stgo_cons_bupa  <- stgo_cons_bupa  %>% filter(if_any(all_of(cols_cons), is.na))
na_post_valpo_cons_inte <- valpo_cons_inte %>% filter(if_any(all_of(cols_cons), is.na))
na_post_stgo_cons_inte1 <- stgo_cons_inte1 %>% filter(if_any(all_of(cols_cons), is.na))
na_post_stgo_cons_inte2 <- stgo_cons_inte2 %>% filter(if_any(all_of(cols_cons), is.na))

na_post_valpo_diag_bupa <- valpo_diag_bupa %>% filter(if_any(all_of(cols_diag), is.na))
na_post_stgo_diag_bupa  <- stgo_diag_bupa  %>% filter(if_any(all_of(cols_diag), is.na))
na_post_valpo_diag_inte <- valpo_diag_inte %>% filter(if_any(all_of(cols_diag), is.na))
na_post_stgo_diag_inte1 <- stgo_diag_inte1 %>% filter(if_any(all_of(cols_diag), is.na))
na_post_stgo_diag_inte2 <- stgo_diag_inte2 %>% filter(if_any(all_of(cols_diag), is.na))

if (nrow(na_post_valpo_cons_bupa) + nrow(na_post_stgo_cons_bupa) +
    nrow(na_post_valpo_cons_inte) + nrow(na_post_stgo_cons_inte1) + nrow(na_post_stgo_cons_inte2) +
    nrow(na_post_valpo_diag_bupa) + nrow(na_post_stgo_diag_bupa) +
    nrow(na_post_valpo_diag_inte) + nrow(na_post_stgo_diag_inte1) + nrow(na_post_stgo_diag_inte2) > 0) {
  warning("Missing values remain after the GAM imputation. Check before continuing.")
}

# ==============================================================================
# IMPUTATION SUMMARY (N AND % BY SERIES)
# ==============================================================================

resumen_imputacion <- tibble::tribble(
  ~serie,             ~series,                   ~region,      ~data,          ~n_total,                    ~n_na_raw,                    ~n_na_pre_gam,                ~n_na_post_gam,
  "valpo_cons_bupa",  "VR-HC",                   "Valparaíso", "Consultations",    n_total_valpo_cons_bupa,     na_raw_valpo_cons_bupa,       nrow(na_pre_valpo_cons_bupa), nrow(na_post_valpo_cons_bupa),
  "stgo_cons_bupa",   "MR-HC",                   "Santiago",   "Consultations",    n_total_stgo_cons_bupa,      na_raw_stgo_cons_bupa,        nrow(na_pre_stgo_cons_bupa),  nrow(na_post_stgo_cons_bupa),
  "valpo_cons_inte",  "VR-OMC",                  "Valparaíso", "Consultations",    n_total_valpo_cons_inte,     na_raw_valpo_cons_inte,       nrow(na_pre_valpo_cons_inte), nrow(na_post_valpo_cons_inte),
  "stgo_cons_inte1",  "MR-High-complexity OMC",  "Santiago",   "Consultations",    n_total_stgo_cons_inte1,     na_raw_stgo_cons_inte1,       nrow(na_pre_stgo_cons_inte1), nrow(na_post_stgo_cons_inte1),
  "stgo_cons_inte2",  "MR-Standard OMC",         "Santiago",   "Consultations",    n_total_stgo_cons_inte2,     na_raw_stgo_cons_inte2,       nrow(na_pre_stgo_cons_inte2), nrow(na_post_stgo_cons_inte2),
  "valpo_diag_bupa",  "VR-HC",                   "Valparaíso", "Diagnoses",     n_total_valpo_diag_bupa,     na_raw_valpo_diag_bupa,       nrow(na_pre_valpo_diag_bupa), nrow(na_post_valpo_diag_bupa),
  "stgo_diag_bupa",   "MR-HC",                   "Santiago",   "Diagnoses",     n_total_stgo_diag_bupa,      na_raw_stgo_diag_bupa,        nrow(na_pre_stgo_diag_bupa),  nrow(na_post_stgo_diag_bupa),
  "valpo_diag_inte",  "VR-OMC",                  "Valparaíso", "Diagnoses",     n_total_valpo_diag_inte,     na_raw_valpo_diag_inte,       nrow(na_pre_valpo_diag_inte), nrow(na_post_valpo_diag_inte),
  "stgo_diag_inte1",  "MR-High-complexity OMC",  "Santiago",   "Diagnoses",     n_total_stgo_diag_inte1,     na_raw_stgo_diag_inte1,       nrow(na_pre_stgo_diag_inte1), nrow(na_post_stgo_diag_inte1),
  "stgo_diag_inte2",  "MR-Standard OMC",         "Santiago",   "Diagnoses",     n_total_stgo_diag_inte2,     na_raw_stgo_diag_inte2,       nrow(na_pre_stgo_diag_inte2), nrow(na_post_stgo_diag_inte2)
) %>%
  mutate(
    n_structural_zero   = n_na_raw - n_na_pre_gam,
    n_imputed_gam       = n_na_pre_gam - n_na_post_gam,
    n_filled_total      = n_structural_zero + n_imputed_gam,
    pct_structural_zero = round(100 * n_structural_zero / n_total, 2),
    pct_imputed_gam     = round(100 * n_imputed_gam / n_total, 2),
    pct_filled_total    = round(100 * n_filled_total / n_total, 2)
  )

print(resumen_imputacion, width = Inf)

write.csv(
  resumen_imputacion,
  file.path(TAB_DIR, "imputation_summary.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)

# ==============================================================================
# FORMATTED TABLE (T1)
# ==============================================================================

t1 <- resumen_imputacion %>%
  mutate(series = factor(series, levels = SERIES_LABELS)) %>%
  arrange(data, series) %>%
  transmute(
    data   = as.character(data),
    series = as.character(series),
    days   = fmt_n(n_total),
    zero   = paste0(fmt_n(n_structural_zero), " (", fmt_num(pct_structural_zero, 1), ")"),
    gam    = paste0(fmt_n(n_imputed_gam),     " (", fmt_num(pct_imputed_gam, 1), ")"),
    filled = paste0(fmt_n(n_filled_total),    " (", fmt_num(pct_filled_total, 1), ")")
  )

save_table(
  list(df = t1), TAB_DIR, "missing_T1_missing_days",
  "Table 1. Days with missing counts and how they were filled, by facility group.",
  c(paste0("Days: days in the daily count files of the series. Structural zeros: missing days on which the facility ",
           "does not open (HC: Sundays and holidays; OMC: holidays), set to 0. GAM: remaining ",
           "missing days, imputed with a quasi-Poisson GAM (smooth time trend and random effect of ",
           "the day of the week). A day counts as missing if any outcome of the data type is missing."),
    NOTE_SERIES,
    period_note(daily_long$fecha)),
  labels = c(data = "Data", series = "Facility group", days = "Days",
             zero = "Structural zeros, n (%)", gam = "Imputed with GAM, n (%)",
             filled = "Total filled, n (%)"),
  widths = c(1.3, 1.9, 0.9, 1.7, 1.7, 1.6)
)
save_all_tables(TAB_DIR, "missing_tables")

# ==============================================================================
# REMOVAL OF NON-OPERATIONAL DAYS
# ==============================================================================

valpo_cons_bupa <- limpiar_bupa(valpo_cons_bupa)
stgo_cons_bupa  <- limpiar_bupa(stgo_cons_bupa)

valpo_diag_bupa <- limpiar_bupa(valpo_diag_bupa)
stgo_diag_bupa  <- limpiar_bupa(stgo_diag_bupa)

valpo_cons_inte  <- limpiar_integra(valpo_cons_inte)
stgo_cons_inte1  <- limpiar_integra(stgo_cons_inte1)
stgo_cons_inte2  <- limpiar_integra(stgo_cons_inte2)

valpo_diag_inte  <- limpiar_integra(valpo_diag_inte)
stgo_diag_inte1  <- limpiar_integra(stgo_diag_inte1)
stgo_diag_inte2  <- limpiar_integra(stgo_diag_inte2)

# ==============================================================================
# SAVE
# ==============================================================================

save(
  cols_cons, cols_diag,
  valpo_cons_bupa, valpo_cons_inte,
  stgo_cons_bupa, stgo_cons_inte1, stgo_cons_inte2,
  valpo_diag_bupa, valpo_diag_inte,
  stgo_diag_bupa, stgo_diag_inte1, stgo_diag_inte2,
  na_pre_valpo_cons_bupa, na_pre_stgo_cons_bupa,
  na_pre_valpo_cons_inte, na_pre_stgo_cons_inte1, na_pre_stgo_cons_inte2,
  na_pre_valpo_diag_bupa, na_pre_stgo_diag_bupa,
  na_pre_valpo_diag_inte, na_pre_stgo_diag_inte1, na_pre_stgo_diag_inte2,
  na_post_valpo_cons_bupa, na_post_stgo_cons_bupa,
  na_post_valpo_cons_inte, na_post_stgo_cons_inte1, na_post_stgo_cons_inte2,
  na_post_valpo_diag_bupa, na_post_stgo_diag_bupa,
  na_post_valpo_diag_inte, na_post_stgo_diag_inte1, na_post_stgo_diag_inte2,
  resumen_imputacion,
  file = file.path(DIR_PROCESSED, "07_data_imputed.RData")
)