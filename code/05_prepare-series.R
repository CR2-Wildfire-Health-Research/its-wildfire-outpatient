# ==============================================================================
# 05_prepare-series.R
# ==============================================================================
# Purpose:  prepares the daily series: renames variables, assigns each
#           facility to its group (series), builds the outcomes (total, adult
#           and pediatric consultations; respiratory and cardiovascular
#           diagnoses), splits the data into one series per facility group,
#           adds calendar variables and holidays, and describes gaps in the
#           series. Also saves all the series in long format for
#           06_descriptive-counts.R.
# Requires: 00_settings.R and functions/data_prep.R
# Inputs:   data/raw/valpo_cont.RData and stgo_cont.RData (daily series of the
#           paper); if missing, data/processed/04_daily_counts_valpo.RData and
#           _stgo.RData (same format, see data/README.md); data/raw/feriados.csv
#           (column fecha, yyyy-mm-dd)
# Outputs:  data/processed/05_series.RData
# ==============================================================================

source("code/00_settings.R")
source("code/functions/data_prep.R")

# ==============================================================================
# DATA
# ==============================================================================

feriados <- read_csv(file.path(DIR_RAW, "feriados.csv")) %>%
  mutate(fecha = as.Date(fecha))

# Daily counts: the series on which the paper was estimated (data/raw/
# valpo_cont.RData and stgo_cont.RData, built by the cleaning pipeline of the
# project). 04_daily-counts.R rebuilds them from the patient-level records and
# is used only if those files are missing (identical except for 10 Santiago
# diagnoses on 7 days, none in the consultation series).
daily_counts_file <- function(region) {
  given <- file.path(DIR_RAW, paste0(region, "_cont.RData"))
  built <- file.path(DIR_PROCESSED, paste0("04_daily_counts_", region, ".RData"))
  if (file.exists(given)) given else built
}
message("Daily counts: ", daily_counts_file("valpo"), " and ", daily_counts_file("stgo"))

load(daily_counts_file("valpo"))

valpo_cons <- conteo_diario_atenciones
valpo_diag <- conteo_diario_diagnosticos

load(daily_counts_file("stgo"))

stgo_cons <- conteo_diario_atenciones
stgo_diag <- conteo_diario_diagnosticos

# ==============================================================================
# VARIABLE NAMES
# ==============================================================================

# Calendar variables are dropped and rebuilt later
valpo_cons <- valpo_cons %>%
  rename(fecha = fecha_atencion,
         centro = nombre_centro_medico,
         total = total_atenciones) %>%
  dplyr::select(-any_of(c("anio", "mes", "dia_semana", "semana")))

valpo_diag <- valpo_diag %>%
  rename(fecha = fecha_atencion,
         centro = nombre_centro_medico,
         total = total_diagnosticos) %>%
  dplyr::select(-any_of(c("anio", "mes", "dia_semana", "semana")))

stgo_cons <- stgo_cons %>%
  rename(fecha = fecha_atencion,
         centro = grupo_centro,
         total = total_atenciones) %>%
  dplyr::select(-any_of(c("anio", "mes", "dia_semana", "semana")))

stgo_diag <- stgo_diag %>%
  rename(fecha = fecha_atencion,
         centro = grupo_centro,
         total = total_diagnosticos) %>%
  dplyr::select(-any_of(c("anio", "mes", "dia_semana", "semana")))

# ==============================================================================
# FACILITY GROUPS
# ==============================================================================

# centro = series code (VR-HC, VR-OMC, MR-HC, MR-OMC-high, MR-OMC-standard);
# see classify_facility() in 00_settings.R
valpo_cons$centro <- classify_facility(valpo_cons$centro, "valpo")
valpo_diag$centro <- classify_facility(valpo_diag$centro, "valpo")
stgo_cons$centro  <- classify_facility(stgo_cons$centro,  "stgo")
stgo_diag$centro  <- classify_facility(stgo_diag$centro,  "stgo")

if (anyNA(c(valpo_cons$centro, valpo_diag$centro, stgo_cons$centro, stgo_diag$centro))) {
  stop("Some facilities could not be assigned to a group. Check classify_facility().")
}

# ==============================================================================
# DETAIL BY SPECIALTY GROUP AND AGE (for 06_descriptive-counts.R)
# ==============================================================================

# Consultations by specialty group and diagnoses by age group, per facility
# group and day, in long format (before any filling of missing values)
SPECIALTY_COLS <- c(
  adulto_general         = "Adult: general medicine",
  adulto_interno         = "Adult: internal medicine",
  adulto_quirurgicas     = "Adult: surgical specialties",
  adulto_otras           = "Adult: other specialties",
  pediatrico_general     = "Pediatric: general medicine",
  pediatrico_interno     = "Pediatric: internal medicine",
  pediatrico_quirurgicas = "Pediatric: surgical specialties",
  pediatrico_otras       = "Pediatric: other specialties"
)
DIAG_AGE_COLS <- c(
  adulto_respiratorio      = "Adult: respiratory",
  pediatria_respiratorio   = "Pediatric: respiratory",
  adulto_cardiovascular    = "Adult: cardiovascular",
  pediatria_cardiovascular = "Pediatric: cardiovascular"
)

detail_long <- function(df, cols) {
  df %>%
    group_by(series = centro, fecha) %>%
    summarise(across(all_of(names(cols)), ~ if (all(is.na(.x))) NA_real_ else sum(.x, na.rm = TRUE)),
              .groups = "drop") %>%
    pivot_longer(all_of(names(cols)), names_to = "detail", values_to = "n") %>%
    mutate(detail = factor(unname(cols[detail]), levels = unname(cols)))
}

daily_specialty <- bind_rows(detail_long(valpo_cons, SPECIALTY_COLS),
                             detail_long(stgo_cons,  SPECIALTY_COLS))
daily_diag_age  <- bind_rows(detail_long(valpo_diag, DIAG_AGE_COLS),
                             detail_long(stgo_diag,  DIAG_AGE_COLS))

# ==============================================================================
# OUTCOMES
# ==============================================================================

# --- Valparaíso diagnoses -----------------------------------------------------
valpo_diag <- valpo_diag %>%
  mutate(
    diag_respiratorio   = pediatria_respiratorio + adulto_respiratorio,
    diag_cardiovascular = pediatria_cardiovascular + adulto_cardiovascular
  ) %>%
  dplyr::select(
    fecha,
    centro,
    diag_respiratorio,
    diag_cardiovascular
  )

# --- Santiago diagnoses -------------------------------------------------------
stgo_diag <- stgo_diag %>%
  mutate(
    diag_respiratorio   = pediatria_respiratorio + adulto_respiratorio,
    diag_cardiovascular = pediatria_cardiovascular + adulto_cardiovascular
  ) %>%
  dplyr::select(
    fecha,
    centro,
    diag_respiratorio,
    diag_cardiovascular
  )

# --- Valparaíso consultations -------------------------------------------------
valpo_cons <- valpo_cons %>%
  mutate(
    consultas_pediatrica =
      pediatrico_general +
      pediatrico_interno +
      pediatrico_quirurgicas +
      pediatrico_otras,
    
    consultas_adulto =
      adulto_general +
      adulto_interno +
      adulto_quirurgicas +
      adulto_otras,
    
    total_consultas = consultas_pediatrica + consultas_adulto
  ) %>%
  dplyr::select(
    fecha,
    centro,
    consultas_pediatrica,
    consultas_adulto,
    total_consultas
  )

# --- Santiago consultations ---------------------------------------------------
stgo_cons <- stgo_cons %>%
  mutate(
    consultas_pediatrica =
      pediatrico_general +
      pediatrico_interno +
      pediatrico_quirurgicas +
      pediatrico_otras,
    
    consultas_adulto =
      adulto_general +
      adulto_interno +
      adulto_quirurgicas +
      adulto_otras,
    
    total_consultas = consultas_pediatrica + consultas_adulto
  ) %>%
  dplyr::select(
    fecha,
    centro,
    consultas_pediatrica,
    consultas_adulto,
    total_consultas
  )

# --- Count variables ----------------------------------------------------------

cols_cons <- c(
  "consultas_pediatrica",
  "consultas_adulto",
  "total_consultas"
)

cols_diag <- c(
  "diag_respiratorio",
  "diag_cardiovascular")

# ==============================================================================
# ONE SERIES PER FACILITY GROUP
# ==============================================================================

# bupa = hospital center (HC); inte = outpatient medical center (OMC). In
# Santiago, inte1 = high-complexity OMC and inte2 = standard OMC.
# --- Valparaíso consultations -------------------------------------------------

valpo_cons_bupa <- valpo_cons %>%
  filter(centro == "VR-HC")

valpo_cons_inte <- valpo_cons %>%
  filter(centro == "VR-OMC")

# --- Santiago consultations ---------------------------------------------------

stgo_cons_bupa <- stgo_cons %>%
  filter(centro == "MR-HC")

stgo_cons_inte1 <- stgo_cons %>%
  filter(centro == "MR-OMC-high")

stgo_cons_inte2 <- stgo_cons %>%
  filter(centro == "MR-OMC-standard")

# --- Valparaíso diagnoses -----------------------------------------------------

valpo_diag_bupa <- valpo_diag %>%
  filter(centro == "VR-HC")

valpo_diag_inte <- valpo_diag %>%
  filter(centro == "VR-OMC")

# --- Santiago diagnoses -------------------------------------------------------

stgo_diag_bupa <- stgo_diag %>%
  filter(centro == "MR-HC")

stgo_diag_inte1 <- stgo_diag %>%
  filter(centro == "MR-OMC-high")

stgo_diag_inte2 <- stgo_diag %>%
  filter(centro == "MR-OMC-standard")

# ==============================================================================
# CALENDAR VARIABLES AND HOLIDAYS
# ==============================================================================

# --- Valparaíso consultations -------------------------------------------------
valpo_cons_bupa <- agregar_variables_tiempo(valpo_cons_bupa)
valpo_cons_inte <- agregar_variables_tiempo(valpo_cons_inte)

# --- Santiago consultations ---------------------------------------------------
stgo_cons_bupa   <- agregar_variables_tiempo(stgo_cons_bupa)
stgo_cons_inte1  <- agregar_variables_tiempo(stgo_cons_inte1)
stgo_cons_inte2  <- agregar_variables_tiempo(stgo_cons_inte2)

# --- Valparaíso diagnoses -----------------------------------------------------
valpo_diag_bupa <- agregar_variables_tiempo(valpo_diag_bupa)
valpo_diag_inte <- agregar_variables_tiempo(valpo_diag_inte)

# --- Santiago diagnoses -------------------------------------------------------
stgo_diag_bupa  <- agregar_variables_tiempo(stgo_diag_bupa)
stgo_diag_inte1 <- agregar_variables_tiempo(stgo_diag_inte1)
stgo_diag_inte2 <- agregar_variables_tiempo(stgo_diag_inte2)

# --- Valparaíso consultations -------------------------------------------------
valpo_cons_bupa <- agregar_feriados(valpo_cons_bupa, feriados)
valpo_cons_inte <- agregar_feriados(valpo_cons_inte, feriados)

# --- Santiago consultations ---------------------------------------------------
stgo_cons_bupa  <- agregar_feriados(stgo_cons_bupa, feriados)
stgo_cons_inte1 <- agregar_feriados(stgo_cons_inte1, feriados)
stgo_cons_inte2 <- agregar_feriados(stgo_cons_inte2, feriados)

# --- Valparaíso diagnoses -----------------------------------------------------
valpo_diag_bupa <- agregar_feriados(valpo_diag_bupa, feriados)
valpo_diag_inte <- agregar_feriados(valpo_diag_inte, feriados)

# --- Santiago diagnoses -------------------------------------------------------
stgo_diag_bupa  <- agregar_feriados(stgo_diag_bupa, feriados)
stgo_diag_inte1 <- agregar_feriados(stgo_diag_inte1, feriados)
stgo_diag_inte2 <- agregar_feriados(stgo_diag_inte2, feriados)

# ==============================================================================
# GAPS IN THE SERIES
# ==============================================================================

# --- Valparaíso consultations -------------------------------------------------
huecos_valpo_cons_bupa <- detectar_huecos(valpo_cons_bupa)
huecos_valpo_cons_inte <- detectar_huecos(valpo_cons_inte)

# --- Santiago consultations ---------------------------------------------------
huecos_stgo_cons_bupa  <- detectar_huecos(stgo_cons_bupa)
huecos_stgo_cons_inte1 <- detectar_huecos(stgo_cons_inte1)
huecos_stgo_cons_inte2 <- detectar_huecos(stgo_cons_inte2)

# --- Valparaíso diagnoses -----------------------------------------------------
huecos_valpo_diag_bupa <- detectar_huecos(valpo_diag_bupa)
huecos_valpo_diag_inte <- detectar_huecos(valpo_diag_inte)

# --- Santiago diagnoses -------------------------------------------------------
huecos_stgo_diag_bupa  <- detectar_huecos(stgo_diag_bupa)
huecos_stgo_diag_inte1 <- detectar_huecos(stgo_diag_inte1)
huecos_stgo_diag_inte2 <- detectar_huecos(stgo_diag_inte2)

# --- Valparaíso consultations -------------------------------------------------
analisis_huecos_valpo_cons_bupa <- analizar_huecos(huecos_valpo_cons_bupa, feriados)
analisis_huecos_valpo_cons_inte <- analizar_huecos(huecos_valpo_cons_inte, feriados)

# --- Santiago consultations ---------------------------------------------------
analisis_huecos_stgo_cons_bupa  <- analizar_huecos(huecos_stgo_cons_bupa, feriados)
analisis_huecos_stgo_cons_inte1 <- analizar_huecos(huecos_stgo_cons_inte1, feriados)
analisis_huecos_stgo_cons_inte2 <- analizar_huecos(huecos_stgo_cons_inte2, feriados)

# --- Valparaíso diagnoses -----------------------------------------------------
analisis_huecos_valpo_diag_bupa <- analizar_huecos(huecos_valpo_diag_bupa, feriados)
analisis_huecos_valpo_diag_inte <- analizar_huecos(huecos_valpo_diag_inte, feriados)

# --- Santiago diagnoses -------------------------------------------------------
analisis_huecos_stgo_diag_bupa  <- analizar_huecos(huecos_stgo_diag_bupa, feriados)
analisis_huecos_stgo_diag_inte1 <- analizar_huecos(huecos_stgo_diag_inte1, feriados)
analisis_huecos_stgo_diag_inte2 <- analizar_huecos(huecos_stgo_diag_inte2, feriados)

# ==============================================================================
# ALL SERIES IN LONG FORMAT (for 06_descriptive-counts.R)
# ==============================================================================

# One row per series, outcome and day, before any filling of missing values.
# operational = FALSE on days when the facility does not open (HC: Sundays and
# holidays; OMC: holidays).
to_long <- function(df, serie, cols) {
  df %>%
    transmute(series = serie, fecha, dia_semana, feriado, across(all_of(cols))) %>%
    pivot_longer(all_of(cols), names_to = "outcome", values_to = "n")
}

daily_long <- bind_rows(
  to_long(valpo_cons_bupa, "VR-HC",           cols_cons),
  to_long(valpo_cons_inte, "VR-OMC",          cols_cons),
  to_long(stgo_cons_bupa,  "MR-HC",           cols_cons),
  to_long(stgo_cons_inte1, "MR-OMC-high",     cols_cons),
  to_long(stgo_cons_inte2, "MR-OMC-standard", cols_cons),
  to_long(valpo_diag_bupa, "VR-HC",           cols_diag),
  to_long(valpo_diag_inte, "VR-OMC",          cols_diag),
  to_long(stgo_diag_bupa,  "MR-HC",           cols_diag),
  to_long(stgo_diag_inte1, "MR-OMC-high",     cols_diag),
  to_long(stgo_diag_inte2, "MR-OMC-standard", cols_diag)
) %>%
  mutate(operational = if_else(is_hospital(series),
                               dia_semana != "Dom" & feriado == 0,
                               feriado == 0))

# ==============================================================================
# SAVE
# ==============================================================================

save(
  cols_cons, cols_diag, feriados, daily_long, daily_specialty, daily_diag_age,
  SPECIALTY_COLS, DIAG_AGE_COLS,
  valpo_cons_bupa, valpo_cons_inte,
  stgo_cons_bupa, stgo_cons_inte1, stgo_cons_inte2,
  valpo_diag_bupa, valpo_diag_inte,
  stgo_diag_bupa, stgo_diag_inte1, stgo_diag_inte2,
  huecos_valpo_cons_bupa, huecos_valpo_cons_inte,
  huecos_stgo_cons_bupa, huecos_stgo_cons_inte1, huecos_stgo_cons_inte2,
  huecos_valpo_diag_bupa, huecos_valpo_diag_inte,
  huecos_stgo_diag_bupa, huecos_stgo_diag_inte1, huecos_stgo_diag_inte2,
  analisis_huecos_valpo_cons_bupa, analisis_huecos_valpo_cons_inte,
  analisis_huecos_stgo_cons_bupa, analisis_huecos_stgo_cons_inte1, analisis_huecos_stgo_cons_inte2,
  analisis_huecos_valpo_diag_bupa, analisis_huecos_valpo_diag_inte,
  analisis_huecos_stgo_diag_bupa, analisis_huecos_stgo_diag_inte1, analisis_huecos_stgo_diag_inte2,
  file = file.path(DIR_PROCESSED, "05_series.RData")
)
