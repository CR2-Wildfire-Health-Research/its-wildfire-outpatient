# ==============================================================================
# 01_clean-valpo.R
# ==============================================================================
# Purpose:  cleans the scheduled outpatient records of the Valparaíso Region
#           (one hospital center, Clinica_01, and one outpatient medical
#           center, CentroMedico_01): duplicates, insurance categories, age,
#           specialty groups, exclusion of telemedicine and exams/procedures,
#           and diagnoses in wide format (one row per episode).
# Requires: 00_settings.R
# Inputs:   data/raw/df_pacientes_anon.csv, data/raw/df_diagnostico_anon.csv,
#           data/raw/especialidades_agrupadas.xlsx
# Outputs:  data/processed/01_clean_valpo.RData
# ==============================================================================

source("code/00_settings.R")

# ==============================================================================
# LOAD DATA
# ==============================================================================

# Input datasets (not publicly available due to confidentiality agreements).
# The files are large (about 8.75 and 10 million rows), so they are read with
# data.table::fread() as text, the Valparaíso rows are kept and only then the
# columns are converted with the same types that readr::read_csv() would guess
# for the whole file. The result is the same as read_csv() + filter(), with
# much less memory.
read_csv_subset <- function(path, keep) {
  spec <- spec_csv(path, guess_max = 1000, show_col_types = FALSE)
  d <- fread(path, colClasses = "character", na.strings = c("", "NA"), showProgress = TRUE)
  d <- d[keep(d)]
  type_convert(as_tibble(d), col_types = spec)
}

# Filter records from the Valparaíso study area
atencion_valpo <- read_csv_subset(
  file.path(DIR_RAW, "df_pacientes_anon.csv"), # n = 8750044
  function(d) d$region == "V - Regi\u00f3n de Valpara\u00edso" &       # n = 483365
    d$centro %in% c("Clinica_01", "CentroMedico_01")
)

diag_valpo <- read_csv_subset(
  file.path(DIR_RAW, "df_diagnostico_anon.csv"),
  function(d) d$centro %in% c("Clinica_01", "CentroMedico_01")
)
gc()

# ==============================================================================
# CLEAN OUTPATIENT DATA
# ==============================================================================

# Remove exact duplicate records
atencion_valpo <- atencion_valpo[!duplicated(atencion_valpo), ]

# Identify duplicated episodes
episodios_duplicados <- atencion_valpo %>% 
  group_by(episodio) %>% 
  filter(n() > 1) %>% 
  pull(episodio) %>% 
  unique()

# Handle duplicated episodes
atencion_valpo <- atencion_valpo %>%
  group_by(episodio) %>%
  filter(!(fecha_atencion == as.Date("2023-11-03") & motivo_consulta == "Presión elevada")) %>%
  filter(!(episodio %in% episodios_duplicados) | !is.na(motivo_consulta)) %>%
  ungroup()

# Harmonize insurance categories
atencion_valpo <- atencion_valpo %>%
  mutate(
    prevision_cat = case_when(
      # FONASA and related variants
      str_detect(toupper(prevision), "FONASA|FONDO NACIONAL DE SALUD") ~ "FONASA",
      
      # ISAPRE and related private insurance providers
      str_detect(toupper(prevision), "ISAPRE|OPTIMA|ESENCIAL|Isapre") ~ "ISAPRE",
      
      # Other known insurance/payment categories
      prevision %in% c(
        "Particular",
        "Mutual de Seguridad",
        "Instituto de Seguridad Laboral",
        "MUTUAL DE SEGURIDAD C.CH.C"
      ) ~ "OTROS",
      
      # Additional special cases
      str_detect(toupper(prevision), "ASISTENCIA|SEGUROS|MUTUAL|HOSPITAL|CLINICA") ~ "OTROS",
      
      # Missing values
      is.na(prevision) ~ NA_character_,
      
      TRUE ~ "OTROS"
    )
  )

# Remove impossible ages and create age categories
atencion_valpo <- atencion_valpo %>%
  filter(as.Date(fecha_atencion) >= as.Date(fecha_nacimiento_paciente)) %>%
  mutate(
    edad_year = floor(
      interval(
        as.Date(fecha_nacimiento_paciente),
        as.Date(fecha_atencion)
      ) / years(1)
    ),
    edad_cat = case_when(
      edad_year >= 0  & edad_year <= 5  ~ "Infancia (0-5 años)",
      edad_year >= 6  & edad_year <= 14 ~ "Niñez (6-14 años)",
      edad_year >= 15 & edad_year <= 59 ~ "Adultez (15-59 años)",
      edad_year >= 60 ~ "Vejez (60+ años)",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(edad_year >= 0 & edad_year <= 120)

# Remove missing or implausible age values
n_inicial <- nrow(atencion_valpo)

atencion_valpo <- atencion_valpo %>%
  filter(!is.na(edad) & edad <= 120)

n_final <- nrow(atencion_valpo)

cat("Removed", n_inicial - n_final, "records with age > 120 or missing values.\n")

# Create pediatric/adult patient categories
atencion_valpo <- atencion_valpo %>%
  mutate(
    tipo_paciente = case_when(
      edad_year < 15 ~ "Pediatrico",
      edad_year >= 15 ~ "Adulto",
      is.na(edad_year) ~ NA_character_
    )
  )

# Region of origin of the patient (used in 03_descriptive-valpo.R, as in
# 02_clean-stgo.R)
comunas_quinta_region <- c(
  "Quintero", "Santo Domingo", "Valparaíso", "Viña del Mar", "Villa Alemana",
  "La Ligua", "Quillota", "Limache", "Los Andes", "San Antonio", "Algarrobo",
  "Cabildo", "Concón", "El Quisco", "Puchuncaví", "La Calera", "Cartagena",
  "Petorca", "Zapallar", "San Felipe", "Calle Larga", "Catemu", "Llay-Llay",
  "Nogales", "Santa María", "Putaendo", "Panquehue", "Olmué", "Hijuelas",
  "Rinconada", "Casablanca", "Papudo", "La Cruz"
)
comunas_metropolitana <- c(
  "Santiago", "Cerrillos", "Cerro Navia", "Conchalí", "El Bosque",
  "Estación Central", "Huechuraba", "Independencia", "La Cisterna",
  "La Florida", "La Granja", "La Pintana", "La Reina", "Las Condes",
  "Lo Barnechea", "Lo Espejo", "Lo Prado", "Macul", "Maipú",
  "Ñuñoa", "Pedro Aguirre Cerda", "Peñalolén", "Providencia", "Pudahuel",
  "Quilicura", "Quinta Normal", "Recoleta", "Renca", "San Joaquín",
  "San Miguel", "San Ramón", "Vitacura", "Puente Alto", "Pirque", "San José de Maipo",
  "Colina", "Lampa", "Til Til", "Buin", "Calera de Tango", "Paine", "Peñaflor",
  "Padre Hurtado", "Isla de Maipo", "El Monte", "Talagante", "Curacaví", "María Pinto", "Melipilla", "Alhué"
)

# Create the 'region_procedencia' variable
atencion_valpo <- atencion_valpo %>%
  mutate(
    region_procedencia = case_when(
      comuna_paciente %in% comunas_quinta_region ~ "Región de Valparaíso",
      comuna_paciente %in% comunas_metropolitana ~ "Región Metropolitana de Santiago",
      !is.na(comuna_paciente) ~ "Otras regiones",
      TRUE ~ NA_character_
    )
  )

# ==============================================================================
# SPECIALTY CLASSIFICATION
# ==============================================================================

ruta_excel <- file.path(DIR_RAW, "especialidades_agrupadas.xlsx")

extraer_listas_wide <- function(path, sheet) {
  df <- readxl::read_excel(path, sheet = sheet, col_names = FALSE)
  df <- as.data.frame(df)
  subcats <- as.character(unlist(df[1, ]))
  res <- list()
  
  for (i in seq(1, ncol(df), by = 2)) {
    nombre_subcat <- subcats[i]
    if (is.na(nombre_subcat) || nombre_subcat == "") next
    
    vals <- df[-1, i, drop = TRUE]
    vals <- vals[!is.na(vals) & vals != ""]
    vals <- as.character(vals)
    vals <- unique(str_trim(vals))
    
    if (length(vals)) {
      res[[nombre_subcat]] <- vals
    }
  }
  res
}

# Read lists per sheet
lst_ped      <- extraer_listas_wide(ruta_excel, "Pediatría")
lst_ad_gen   <- extraer_listas_wide(ruta_excel, "Adultos general")
lst_ad_int   <- extraer_listas_wide(ruta_excel, "(A) medicina interna")
lst_ad_quir  <- extraer_listas_wide(ruta_excel, "(A) especialidades quirúrgicas")
lst_ad_otras <- extraer_listas_wide(ruta_excel, "(A) otras especialidades")

# Convert to uppercase for robust matching
up <- function(x) unique(str_trim(str_to_upper(x)))

# --- Pediatrics ---------------------------------------------------------------
ped_general <- up(lst_ped[["Pediatría general"]])
ped_interna <- up(lst_ped[["Medicina interna"]])
ped_quirurgicas <- up(lst_ped[["Especialidades quirúrgicas"]])
ped_otras_especialidades <- up(lst_ped[["Otras especialidades"]])
ped_tele <- up(lst_ped[["Telemedicina"]])

# --- Adults -------------------------------------------------------------------
ad_general <- up(lst_ad_gen[["Medicina general"]])
ad_interna <- up(lst_ad_gen[["Medicina interna"]])
ad_quirurgicas <- up(lst_ad_gen[["Especialidades quirurgicas"]])
ad_otras_especialidades <- up(lst_ad_gen[["Otras especialidades"]])
ad_tele <- up(lst_ad_gen[["Telemedicina"]])
ad_examenes_procedimientos <- up(lst_ad_gen[["Procedimientos/examenes/terapias"]])
ad_otras_profesiones <- up(lst_ad_gen[["Otras profesiones"]])

# Reinforce categories with additional sheets
ad_interna <- up(c(ad_interna, unlist(lst_ad_int, use.names = FALSE)))
ad_quirurgicas <- up(c(ad_quirurgicas, unlist(lst_ad_quir, use.names = FALSE)))
ad_otras_especialidades <- up(c(ad_otras_especialidades, unlist(lst_ad_otras, use.names = FALSE)))

# Pattern matching for specialty detection
pat_proc <- regex(
  "EXAM|PROCED|TERAP|MUESTR|TOMA|ECOGINECOL|VIDEO DIGEST|QUIMIOT|ECOCARDIO|TEST ESF|LAB CLINICO|ELECTROCARDIOGRAMA|RAYOS|VACUNAT|HOLTER|ECOTOMOGRAFIA|RES MAGNET|IMPLANTOLOGIA",
  ignore_case = TRUE
)

pat_tele <- regex("TELE", ignore_case = TRUE)
pat_ped  <- regex("PEDIAT|INFANT|NEONAT", ignore_case = TRUE)

# Apply specialty classification
atencion_valpo <- atencion_valpo %>%
  mutate(
    .espec_upper = str_to_upper(str_trim(as.character(especprof))),
    espec_grupo = case_when(
      is.na(especprof) | .espec_upper == "" ~ "NA",
      
      # Pediatrics
      .espec_upper %in% ped_general ~ "Pediatrico-general",
      .espec_upper %in% ped_interna ~ "Pediatrico-interno",
      .espec_upper %in% ped_quirurgicas ~ "Pediatrico-quirurgicas",
      .espec_upper %in% ped_otras_especialidades ~ "Pediatrico-otras especialidades",
      .espec_upper %in% ped_tele ~ "Pediatrico-telemedicina",
      
      # Adults
      .espec_upper %in% ad_general ~ "Adulto-general",
      .espec_upper %in% ad_interna ~ "Adulto-interno",
      .espec_upper %in% ad_quirurgicas ~ "Adulto-quirurgicas",
      .espec_upper %in% ad_otras_especialidades ~ "Adulto-otras especialidades",
      .espec_upper %in% ad_tele ~ "Adulto-telemedicina",
      .espec_upper %in% ad_examenes_procedimientos ~ "Adulto-examenes y procedimientos",
      .espec_upper %in% ad_otras_profesiones ~ "Adulto-otras especialidades", # Group with other specialties
      
      # Text-based fallback classification
      str_detect(.espec_upper, pat_tele) & str_detect(.espec_upper, pat_ped) ~ "Pediatrico-telemedicina",
      str_detect(.espec_upper, pat_tele) ~ "Adulto-telemedicina",
      
      str_detect(.espec_upper, pat_proc) & str_detect(.espec_upper, pat_ped) ~ "Pediatrico-examenes y procedimientos",
      str_detect(.espec_upper, pat_proc) ~ "Adulto-examenes y procedimientos",
      
      str_detect(.espec_upper, pat_ped) ~ "Pediatrico-otras especialidades",
      
      TRUE ~ "Adulto-otras especialidades"
    )
  ) %>%
  select(-.espec_upper)

# ==============================================================================
# EXCLUDE TELEMEDICINE AND UNUSED VARIABLES
# ==============================================================================

# Number of records before exclusions
cat("Number of records before excluding telemedicine:", nrow(atencion_valpo), "\n")

# Exclude telemedicine and exams/procedures
atencion_valpo <- atencion_valpo %>%
  filter(!str_detect(espec_grupo, "telemedicina")) %>% # remove telemedicine
  filter(!str_detect(espec_grupo, "examenes y procedimientos")) %>% # remove procedures/exams
  select(
    -peso,
    -talla,
    -pulso,
    -pa_sistolica,
    -tension_diastolica,
    -tabaco,
    -comorbilidad,
    -edad,
    -edadmes,
    -edadia
  ) # remove unused variables

# Number of records after exclusions
cat("Number of records after excluding telemedicine and exams/procedures:", nrow(atencion_valpo), "\n")

# ==============================================================================
# DESCRIPTIVE ANALYSES
# ==============================================================================

# Overview of outpatient dataset
names(atencion_valpo)
sapply(atencion_valpo, class)

data.frame(table(atencion_valpo$centro_medico))

# Number of visits by center and year
table(atencion_valpo$centro_medico, year(atencion_valpo$fecha_atencion))
# Note: observations from 2021 were removed after duplicate cleaning and ILT exclusion

# Insurance categories
table(atencion_valpo$prevision_cat, useNA = "always")

# Sex distribution
table(atencion_valpo$sexo_paciente)
# Note: "Otros" is retained as originally recorded

# Age categories
tabla_edad <- atencion_valpo %>%
  count(edad_cat) %>%
  mutate(
    porcentaje = round(n / sum(n) * 100, 1)
  )

print(tabla_edad)

# Sick leave
table(atencion_valpo$licencia_medica)

# Patient type
table(atencion_valpo$tipo_paciente, useNA = "always")

# Create a more detailed version combining age and specialty
atencion_valpo_espec <- atencion_valpo %>%
  mutate(
    tipo_paciente_detallado = case_when(
      edad_year < 15 & str_detect(espec_grupo, "Pediatrico") ~ "Pediatrico - Especialidad concordante",
      edad_year < 15 & str_detect(espec_grupo, "Adulto") ~ "Pediatrico - Especialidad no concordante",
      edad_year >= 15 & str_detect(espec_grupo, "Adulto") ~ "Adulto - Especialidad concordante",
      edad_year >= 15 & str_detect(espec_grupo, "Pediatrico") ~ "Adulto - Especialidad no concordante",
      is.na(edad_year) ~ NA_character_,
      TRUE ~ "Caso no clasificado"
    )
  )

# Check age-specialty concordance
table(atencion_valpo_espec$tipo_paciente_detallado, useNA = "always")

# ==============================================================================
# DIAGNOSTIC DATA CLEANING
# ==============================================================================

# Remove exact duplicate records
diag_valpo <- diag_valpo[!duplicated(diag_valpo), ]

# Reshape to wide format (multiple diagnoses per episode)
diag2_valpo <- diag_valpo %>%
  group_by(episodio) %>%
  mutate(diagnostico_num = row_number()) %>%
  ungroup() %>%
  pivot_wider(
    id_cols = c(episodio, documento, paciente, centro),
    names_from = diagnostico_num,
    values_from = c(codigo_diagnostico_ybupa0k903),
    values_fn = list(codigo_diagnostico_ybupa0k903 = first),
    names_glue = "codigo_diag_{diagnostico_num}"
  ) %>%
  select(-paciente, -centro)

# ==============================================================================
# FINAL MERGE AND SAVE
# ==============================================================================

# Merge outpatient and diagnostic datasets
df_valpo <- left_join(atencion_valpo, diag2_valpo, by = "episodio")

# Remove duplicated episodes and keep valid diagnoses
df_final_valpo <- df_valpo %>%
  group_by(episodio) %>%
  filter(!is.na(codigo_diag_1)) %>%
  filter(n() == 1 | !duplicated(episodio)) %>%
  ungroup()

# Save cleaned dataset
save(
  atencion_valpo,
  df_final_valpo,
  file = file.path(DIR_PROCESSED, "01_clean_valpo.RData")
)
