# ==============================================================================
# 04_daily-counts.R
# ==============================================================================
# Purpose:  builds the daily counts of consultations (by specialty group and
#           age) and of respiratory and cardiovascular diagnoses (ICD-10
#           chapters X and IX) for each facility, on a complete daily calendar.
#           Days without any record are left missing (NA) and are filled in
#           07_imputation.R. Part A: Valparaíso; part B: Santiago.
# Requires: 00_settings.R, 01_clean-valpo.R and 02_clean-stgo.R
# Inputs:   data/processed/01_clean_valpo.RData, 02_clean_stgo.RData and
#           02_diagnoses_long_stgo.RData
# Outputs:  data/processed/04_daily_counts_valpo.RData
#           data/processed/04_daily_counts_stgo.RData
#           (same format as data/raw/valpo_cont.RData and stgo_cont.RData;
#           read by 05_prepare-series.R)
# ==============================================================================

source("code/00_settings.R")

# Days without any consultation record at a facility are set to NA in the
# saved daily counts. They are filled in 07_imputation.R: structural zeros on days the facility does not
# open and GAM imputation on the other days. On days with consultations, a
# diagnosis count of 0 is a real 0.
mark_days_without_records <- function(cons, diag, cons_raw, centro_col) {
  key     <- function(d) paste(d$fecha_atencion, d[[centro_col]])
  no_data <- !(key(cons) %in% key(cons_raw))
  cols_c  <- c(grep("^(pediatrico|adulto)_", names(cons), value = TRUE), "total_atenciones")
  cons[no_data, cols_c] <- NA
  no_data_d <- !(key(diag) %in% key(cons_raw))
  cols_d  <- intersect(names(diag)[sapply(diag, is.numeric)],
                       c(grep("^(pediatria|adulto)_", names(diag), value = TRUE),
                         "total_diagnosticos", "resp_cardiovasculares_total"))
  diag[no_data_d, cols_d] <- NA
  list(cons = cons, diag = diag)
}

# ##############################################################################
# PART A: VALPARAÍSO
# ##############################################################################

# ==============================================================================
# LOAD DATA
# ==============================================================================
load(file.path(DIR_PROCESSED, "01_clean_valpo.RData"))
# Diagnoses in long format (one row per diagnosis), with the ICD-10 chapter of
# each code
# ICD-10 classification function
clasificar_cie10_simple <- function(codigo) {
  if (is.na(codigo)) return(NA_character_)
  
  codigo_clean <- toupper(trimws(codigo))
  letra <- substr(codigo_clean, 1, 1)
  numero <- as.numeric(substr(codigo_clean, 2, 3))
  
  if (str_detect(codigo_clean, "^GES\\d+")) {
    return("GES")
  }
  
  case_when(
    letra %in% c("A", "B") ~ "Enf_Infecciosas",
    letra == "C" ~ "Tumores",
    letra == "D" ~ ifelse(!is.na(numero) & numero >= 0 & numero <= 49, "Tumores", "Enf_Sangre"),
    letra == "E" ~ "Endocrino_Metabolicas",
    letra == "F" ~ "Trastornos_Mentales",
    letra == "G" ~ "Enf_Sistema_Nervioso",
    letra == "H" ~ ifelse(!is.na(numero) & numero >= 0 & numero <= 59, "Enf_Ojo", "Enf_Oido"),
    letra == "I" ~ "Enf_Cardiovasculares",
    letra == "J" ~ "Enf_Respiratorias",
    letra == "K" ~ "Enf_Digestivas",
    letra == "L" ~ "Enf_Piel",
    letra == "M" ~ "Enf_Osteomusculares",
    letra == "N" ~ "Enf_Genitourinarias",
    letra == "O" ~ "Embarazo_Parto",
    letra == "P" ~ "Afecciones_Perinatales",
    letra == "Q" ~ "Malformaciones_Congenitas",
    letra == "R" ~ "Sintomas_no_clasificados",
    letra %in% c("S", "T") ~ "Traumatismos_Envenenamientos",
    letra %in% c("V", "W", "X", "Y") ~ "Causas_Externas_morbilidad_mortalidad",
    letra == "Z" ~ "Factores_Salud",
    TRUE ~ "Codigo_interno"
  )
}

# Apply classification
df_final_valpo <- df_final_valpo %>%
  mutate(
    across(
      starts_with("codigo_diag_"),
      ~ map_chr(., clasificar_cie10_simple),
      .names = "clasif_{.col}"
    )
  )

df_final_valpo <- df_final_valpo %>%
  mutate(
    across(
      starts_with("codigo_diag_"),
      ~ map_chr(., clasificar_cie10_simple),
      .names = "clasif_{.col}"
    )
  )

diag_cols <- names(df_final_valpo)[str_detect(names(df_final_valpo), "^codigo_diag_")]

# Convert to long format: one diagnosis per row
df_long_diag <- df_final_valpo %>%
  pivot_longer(
    cols = all_of(diag_cols),
    names_to = "diag_num",
    values_to = "codigo_diag",
    values_drop_na = TRUE
  ) %>%
  mutate(
    tipo_paciente = ifelse(edad_year < 15, "Niño", "Adulto"),
    codigo_diag = str_trim(toupper(codigo_diag)),
    clasificacion = map_chr(codigo_diag, clasificar_cie10_simple),
    grupo_edad = edad_cat,
    grupo_especialidad = espec_grupo
  )


# ==============================================================================
# DAILY VISIT COUNTS
# ==============================================================================
# 3.1 Build master calendar (date x facility)
seq_fechas <- data.frame(
  fecha_atencion = seq(min(atencion_valpo$fecha_atencion), max(atencion_valpo$fecha_atencion), by = "day")
)
centros <- data.frame(nombre_centro_medico = unique(atencion_valpo$nombre_centro_medico))
calendario <- merge(seq_fechas, centros, all = TRUE)

# 3.2 Grouped daily counts
conteo_diario_atenciones_raw <- atencion_valpo %>%
  filter(!is.na(espec_grupo) & espec_grupo != "NA") %>%
  group_by(fecha_atencion, nombre_centro_medico) %>%
  summarise(
    pediatrico_general     = sum(espec_grupo == "Pediatrico-general"),
    pediatrico_interno     = sum(espec_grupo == "Pediatrico-interno"),
    pediatrico_quirurgicas = sum(espec_grupo == "Pediatrico-quirurgicas"),
    pediatrico_otras       = sum(espec_grupo == "Pediatrico-otras especialidades"),
    
    adulto_general         = sum(espec_grupo == "Adulto-general"),
    adulto_interno         = sum(espec_grupo == "Adulto-interno"),
    adulto_quirurgicas     = sum(espec_grupo == "Adulto-quirurgicas"),
    adulto_otras           = sum(espec_grupo == "Adulto-otras especialidades"),
    
    total_atenciones = n(),
    .groups = "drop"
  )

# 3.3 Join with calendar (fill missing dates with zeros)
conteo_diario_atenciones <- calendario %>%
  left_join(conteo_diario_atenciones_raw, by = c("fecha_atencion", "nombre_centro_medico")) %>%
  mutate(across(c(starts_with("pediatrico_"), starts_with("adulto_"), total_atenciones), 
                ~ replace_na(., 0))) %>%
  mutate(
    anio       = year(fecha_atencion),
    mes        = month(fecha_atencion, label = TRUE, abbr = TRUE),
    dia_semana = wday(fecha_atencion, label = TRUE, abbr = TRUE, week_start = 1),
    semana     = floor_date(fecha_atencion, "week")
  )

# ==============================================================================
# DAILY DIAGNOSIS COUNTS
# ==============================================================================
# 4.1 Patient type classification
df_long_diag <- df_long_diag %>%
  mutate(tipo_paciente = case_when(
    edad_year < 15 ~ "Pediatría",
    edad_year >= 15 ~ "Adulto",
    TRUE ~ NA_character_
  ))

# 4.2 Counts of key diagnoses
conteo_diario_diagnosticos_raw <- df_long_diag %>%
  filter(!is.na(espec_grupo) & espec_grupo != "NA") %>%
  mutate(
    categoria_principal = clasif_codigo_diag_1,
    # Pediatric flags
    pediatria_respiratorio = as.integer(tipo_paciente == "Pediatría" & categoria_principal == "Enf_Respiratorias"),
    pediatria_cardiovascular = as.integer(tipo_paciente == "Pediatría" & categoria_principal == "Enf_Cardiovasculares"),
    pediatria_total = as.integer(tipo_paciente == "Pediatría" & (categoria_principal == "Enf_Respiratorias" | categoria_principal == "Enf_Cardiovasculares")),
    # Adult flags
    adulto_respiratorio = as.integer(tipo_paciente == "Adulto" & categoria_principal == "Enf_Respiratorias"),
    adulto_cardiovascular = as.integer(tipo_paciente == "Adulto" & categoria_principal == "Enf_Cardiovasculares"),
    adulto_total = as.integer(tipo_paciente == "Adulto" & (categoria_principal == "Enf_Respiratorias" | categoria_principal == "Enf_Cardiovasculares"))
  ) %>%
  group_by(fecha_atencion, nombre_centro_medico) %>%
  summarise(across(starts_with(c("pediatria_", "adulto_")), sum, na.rm = TRUE),
            total_diagnosticos = n(),
            .groups = "drop")

# 4.3 Join with calendar
conteo_diario_diagnosticos <- calendario %>%
  distinct(fecha_atencion, nombre_centro_medico) %>%
  left_join(conteo_diario_diagnosticos_raw, by = c("fecha_atencion", "nombre_centro_medico")) %>%
  mutate(across(where(is.numeric), ~ replace_na(., 0))) %>%
  mutate(resp_cardiovasculares_total = pediatria_total + adulto_total)

# ==============================================================================
# SAVE PROCESSED DATA
# ==============================================================================
m <- mark_days_without_records(conteo_diario_atenciones, conteo_diario_diagnosticos,
                               conteo_diario_atenciones_raw, "nombre_centro_medico")
conteo_diario_atenciones   <- m$cons
conteo_diario_diagnosticos <- m$diag
save(conteo_diario_atenciones, conteo_diario_diagnosticos, 
     file = file.path(DIR_PROCESSED, "04_daily_counts_valpo.RData"))

# ##############################################################################
# PART B: SANTIAGO
# ##############################################################################

# ==============================================================================
# LOAD DATA
# ==============================================================================
load(file.path(DIR_PROCESSED, "02_clean_stgo.RData"))
load(file.path(DIR_PROCESSED, "02_diagnoses_long_stgo.RData"))

# ==============================================================================
# DAILY VISIT COUNTS
# ==============================================================================
# 3.1 Build master calendar (date x facility)
seq_fechas <- data.frame(
  fecha_atencion = seq(min(atencion_stgo$fecha_atencion), max(atencion_stgo$fecha_atencion), by = "day")
)
centros <- data.frame(grupo_centro = unique(atencion_stgo$grupo_centro))
calendario <- merge(seq_fechas, centros, all = TRUE)

# 3.2 Grouped counts
conteo_diario_atenciones_raw <- atencion_stgo %>%
  filter(!is.na(espec_grupo) & espec_grupo != "NA") %>%
  group_by(fecha_atencion, grupo_centro) %>%
  summarise(
    pediatrico_general     = sum(espec_grupo == "Pediatrico-general"),
    pediatrico_interno     = sum(espec_grupo == "Pediatrico-interno"),
    pediatrico_quirurgicas = sum(espec_grupo == "Pediatrico-quirurgicas"),
    pediatrico_otras       = sum(espec_grupo == "Pediatrico-otras especialidades"),
    
    adulto_general         = sum(espec_grupo == "Adulto-general"),
    adulto_interno         = sum(espec_grupo == "Adulto-interno"),
    adulto_quirurgicas     = sum(espec_grupo == "Adulto-quirurgicas"),
    adulto_otras           = sum(espec_grupo == "Adulto-otras especialidades"),
    
    total_atenciones = n(),
    .groups = "drop"
  )

# 3.3 Join with calendar (fill missing dates with zeros)
conteo_diario_atenciones <- calendario %>%
  left_join(conteo_diario_atenciones_raw, by = c("fecha_atencion", "grupo_centro")) %>%
  mutate(across(c(starts_with("pediatrico_"), starts_with("adulto_"), total_atenciones), 
                ~ replace_na(., 0))) %>%
  mutate(
    anio       = year(fecha_atencion),
    mes        = month(fecha_atencion, label = TRUE, abbr = TRUE),
    dia_semana = wday(fecha_atencion, label = TRUE, abbr = TRUE, week_start = 1),
    semana     = floor_date(fecha_atencion, "week")
  )

# ==============================================================================
# DAILY DIAGNOSIS COUNTS
# ==============================================================================
# 4.1 Patient type classification
df_long_diag <- df_long_diag %>%
  mutate(tipo_paciente = case_when(
    edad_year < 15 ~ "Pediatría",
    edad_year >= 15 ~ "Adulto",
    TRUE ~ NA_character_
  ))

# 4.2 Counts of key diagnoses
conteo_diario_diagnosticos_raw <- df_long_diag %>%
  filter(!is.na(espec_grupo) & espec_grupo != "NA") %>%
  mutate(
    # The Santiago long table has the chapter of each diagnosis (clasificacion);
    # it has no clasif_codigo_diag_1 column (the Valparaíso one does). CHECK
    # against data/raw/stgo_cont.RData which definition was used.
    categoria_principal = clasificacion,
    # Pediatric flags
    pediatria_respiratorio = as.integer(tipo_paciente == "Pediatría" & categoria_principal == "Enf_Respiratorias"),
    pediatria_cardiovascular = as.integer(tipo_paciente == "Pediatría" & categoria_principal == "Enf_Cardiovasculares"),
    pediatria_total = as.integer(tipo_paciente == "Pediatría" & (categoria_principal == "Enf_Respiratorias" | categoria_principal == "Enf_Cardiovasculares")),
    # Adult flags
    adulto_respiratorio = as.integer(tipo_paciente == "Adulto" & categoria_principal == "Enf_Respiratorias"),
    adulto_cardiovascular = as.integer(tipo_paciente == "Adulto" & categoria_principal == "Enf_Cardiovasculares"),
    adulto_total = as.integer(tipo_paciente == "Adulto" & (categoria_principal == "Enf_Respiratorias" | categoria_principal == "Enf_Cardiovasculares"))
  ) %>%
  group_by(fecha_atencion, grupo_centro) %>%
  summarise(across(starts_with(c("pediatria_", "adulto_")), sum, na.rm = TRUE),
            total_diagnosticos = n(),
            .groups = "drop")

# 4.3 Join with calendar
conteo_diario_diagnosticos <- calendario %>%
  distinct(fecha_atencion, grupo_centro) %>%
  left_join(conteo_diario_diagnosticos_raw, by = c("fecha_atencion", "grupo_centro")) %>%
  mutate(across(where(is.numeric), ~ replace_na(., 0))) %>%
  mutate(resp_cardiovasculares_total = pediatria_total + adulto_total)

# ==============================================================================
# SAVE PROCESSED DATA
# ==============================================================================
m <- mark_days_without_records(conteo_diario_atenciones, conteo_diario_diagnosticos,
                               conteo_diario_atenciones_raw, "grupo_centro")
conteo_diario_atenciones   <- m$cons
conteo_diario_diagnosticos <- m$diag
save(conteo_diario_atenciones, conteo_diario_diagnosticos, 
     file = file.path(DIR_PROCESSED, "04_daily_counts_stgo.RData"))
