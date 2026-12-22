# ==============================================================================
# 02_clean-stgo.R
# ==============================================================================
# Purpose:  cleans the scheduled outpatient records of the Metropolitan Region
#           (Santiago), with the same steps as 01_clean-valpo.R, and groups
#           the facilities: hospital centers (Grupo 1) and outpatient medical
#           centers with >= 50% (Grupo 2, high complexity) or < 50% (Grupo 3,
#           standard) of consultations in medical and surgical specialties.
# Requires: 00_settings.R
# Inputs:   data/raw/df_pacientes_anon.csv, data/raw/df_diagnostico_anon.csv,
#           data/raw/especialidades_agrupadas.xlsx
# Outputs:  data/processed/02_clean_stgo.RData
#           data/processed/02_diagnoses_long_stgo.RData
# ==============================================================================

source("code/00_settings.R")

# ==============================================================================
# LOAD DATA
# ==============================================================================
# Load anonymized data
df_pacientes <- fread(file.path(DIR_RAW, "df_pacientes_anon.csv"),
  showProgress = TRUE
)

df_diagnostico <- fread(file.path(DIR_RAW, "df_diagnostico_anon.csv"),
  showProgress = TRUE
)

# Filter Santiago only
atencion_stgo <- df_pacientes[region == "Región Metropolitana"]

# Exclude Valparaíso centers from diagnosis base
diag_stgo <- df_diagnostico[!centro %in% c("Clinica_01", "CentroMedico_01", "CentroMedico_26")]

rm(df_pacientes, df_diagnostico)
gc()

# ==============================================================================
# CLEAN OUTPATIENT DATA
# ==============================================================================

# Remove complete duplicates
setDT(atencion_stgo)
atencion_stgo <- unique(atencion_stgo)

# Identify and handle episode duplicates
atencion_stgo[, `:=`(
  tiene_motivo = !is.na(motivo_consulta),
  largo_motivo = nchar(motivo_consulta)
)]

# Sort and keep best record per episode
setorder(atencion_stgo, episodio, -tiene_motivo, -largo_motivo)
atencion_stgo <- atencion_stgo[, .SD[1], by = episodio]

# Remove temporary variables
atencion_stgo[, c("tiene_motivo", "largo_motivo") := NULL]

# Check duplicate episodes after cleaning
episodios_duplicados_final <- atencion_stgo[, .N, by = episodio][N > 1]

cat("Duplicate episodes after cleaning:", nrow(episodios_duplicados_final), "\n")

# Convert back to data.frame
setDF(atencion_stgo)

# Clean insurance variable
atencion_stgo <- atencion_stgo %>%
  mutate(
    prevision_cat = case_when(
      str_detect(toupper(prevision), "FONASA|FONDO NACIONAL DE SALUD") ~ "FONASA",
      str_detect(toupper(prevision), "ISAPRE|OPTIMA|ESENCIAL|ISAPRE") ~ "ISAPRE",
      prevision %in% c(
        "Particular",
        "Mutual de Seguridad",
        "Instituto de Seguridad Laboral",
        "MUTUAL DE SEGURIDAD C.CH.C"
      ) ~ "OTROS",
      str_detect(toupper(prevision), "ASISTENCIA|SEGUROS|MUTUAL|HOSPITAL|CLINICA") ~ "OTROS",
      is.na(prevision) ~ NA_character_,
      TRUE ~ "OTROS"
    )
  )

# Create age and age groups
atencion_stgo <- atencion_stgo %>%
  mutate(
    fecha_atencion = as.Date(fecha_atencion),
    fecha_nacimiento_paciente = as.Date(fecha_nacimiento_paciente)
  ) %>%
  filter(fecha_atencion >= fecha_nacimiento_paciente) %>%
  mutate(
    edad_year = floor(interval(fecha_nacimiento_paciente, fecha_atencion) / years(1))
  ) %>%
  filter(!is.na(edad_year) & edad_year >= 0 & edad_year <= 120) %>%
  mutate(
    edad_cat = case_when(
      edad_year <= 5 ~ "Infancia (0-5 años)",
      edad_year <= 14 ~ "Niñez (6-14 años)",
      edad_year <= 59 ~ "Adultez (15-59 años)",
      edad_year >= 60 ~ "Vejez (60+ años)",
      TRUE ~ NA_character_
    )
  )

# Final age validation
n_inicial <- nrow(atencion_stgo)

atencion_stgo <- atencion_stgo %>%
  filter(!is.na(edad) & edad <= 120)

n_final <- nrow(atencion_stgo)

cat("Removed", n_inicial - n_final, "records with age >120 or NA.\n")

# Review facilities by year
data.frame(table(atencion_stgo$centro_medico))

tabla_centros_anio_df <- as.data.frame.matrix(
  table(atencion_stgo$centro_medico, year(atencion_stgo$fecha_atencion))
)

# Remove centers without complete data for 2023-2025
anos <- c("2023", "2024", "2025")

centros_incompletos <- tabla_centros_anio_df %>%
  rownames_to_column("centro_medico") %>%
  filter(if_any(all_of(anos), ~ . == 0)) %>%
  pull(centro_medico)

centros_incompletos

atencion_stgo <- atencion_stgo %>%
  filter(!centro_medico %in% centros_incompletos) %>%
  filter(year(fecha_atencion) != 2021) %>%
  droplevels()

# Build the patient region-of-origin variable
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
atencion_stgo <- atencion_stgo %>%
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

# Improved function to extract data
extraer_listas_corregido <- function(path, sheet) {
  df <- readxl::read_excel(path, sheet = sheet, col_names = TRUE)
  
  res <- list()
  i <- 1
  
  while(i <= ncol(df)) {
    nombre_subcat <- names(df)[i]
    
    if(!is.na(nombre_subcat) && nombre_subcat != "") {
      # The next column (i+1) holds the values
      if((i + 1) <= ncol(df)) {
        vals <- df[[i + 1]]
        vals <- vals[!is.na(vals) & vals != "" & !grepl("^=SUM", vals)]
        
        if(length(vals) > 0) {
          res[[nombre_subcat]] <- unique(str_trim(vals))
        }
      }
    }
    i <- i + 2  # Move to the next pair of columns
  }
  res
}

# Alternative function for sheets with a different structure
extraer_listas_desde_datos <- function(path, sheet) {
  df <- readxl::read_excel(path, sheet = sheet, col_names = FALSE)
  
  res <- list()
  i <- 1
  
  while(i <= ncol(df)) {
    # The category name lives in A1, C1, E1, etc.
    nombre_subcat <- as.character(df[1, i])
    
    if(!is.na(nombre_subcat) && nombre_subcat != "" && !grepl("^=SUM", nombre_subcat)) {
      # The next column holds the values (from row 2 onward)
      if((i + 1) <= ncol(df)) {
        vals <- df[-1, i + 1]  
        vals <- unlist(vals)
        vals <- vals[!is.na(vals) & vals != "" & !grepl("^=SUM", vals)]
        
        if(length(vals) > 0) {
          res[[nombre_subcat]] <- unique(str_trim(vals))
        }
      }
    }
    i <- i + 2
  }
  res
}

# Read corrected lists
lst_ped      <- extraer_listas_desde_datos(ruta_excel, "Pediatría")
lst_ad_gen   <- extraer_listas_desde_datos(ruta_excel, "Adultos general")
lst_ad_int   <- extraer_listas_desde_datos(ruta_excel, "(A) medicina interna")
lst_ad_quir  <- extraer_listas_desde_datos(ruta_excel, "(A) especialidades quirúrgicas")
lst_ad_otras <- extraer_listas_desde_datos(ruta_excel, "(A) otras especialidades")

# Inspect extracted values
print("Pediatría:")
print(lst_ped)

print("Adultos general:")
print(names(lst_ad_gen))

# Convert to uppercase for robust matching
up <- function(x) unique(str_trim(toupper(x)))

# --- Pediatric ----------------------------------------------------------------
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

# Reinforce adult categories using additional sheets
ad_interna <- up(c(ad_interna, unlist(lst_ad_int, use.names = FALSE)))
ad_quirurgicas <- up(c(ad_quirurgicas, unlist(lst_ad_quir, use.names = FALSE)))
ad_otras_especialidades <- up(c(ad_otras_especialidades, unlist(lst_ad_otras, use.names = FALSE)))

# IMPROVED CLASSIFICATION
ruta_excel <- file.path(DIR_RAW, "especialidades_agrupadas.xlsx")

# DIRECT SOLUTION - HARDCODED LISTS BASED ON THE EXCEL FILE
up <- function(x) unique(str_trim(toupper(x)))

# --- PEDIATRIC (Sheet 1) ------------------------------------------------------
ped_general <- up(c("PEDIATRIA", "MEDICINA GENERAL INFANTIL", "PEDIATRIA GENERAL", "PED GENERAL"))
ped_interna <- up(c("ENDOCRINOLOGIA INFANTOJUVENIL", "NEFROLOGIA INFANTIL", "CARDIOLOGIA INFANTIL", 
                    "NEUROLOGIA PEDIATRICA", "INFECTOLOGIA PEDIATRICA"))
ped_quirurgicas <- up(c("UROLOGIA INFANTIL", "CX INFANTIL", "TRAUMA Y ORTOPEDIA INFANTIL", 
                        "TRAUMATOLOGIA INFANTIL", "TRAUMA INF"))
ped_otras_especialidades <- up(c("NEONATOLOGIA"))
ped_tele <- up(c("TELE MEDICINA GENERAL INFANTIL"))

# --- ADULTS (Sheets 2-5) ------------------------------------------------------
# Adult general medicine
ad_general <- up(c("MEDICINA GENERAL", "MEDICINA FAMILIAR", "MEDICINA PREVENTIVA"))

# Adult internal medicine (from sheets 2 and 3)
ad_interna <- up(c("NEUROLOGIA", "INFECTOLOGIA", "CARDIO", "CARDIOLOGIA", "MEDICINA INTERNA", 
                   "MED INTERNA", "HEMATOLOGIA", "GASTROENT", "ONCOLOGIA", "BRONCOPULMONAR", 
                   "ENFERMEDAD RESPIRATORIA ADULTO", "BRONCO", "NEFROLOGIA", "REUMATOLOGIA",
                   "OBESIDAD Y NUTRICION", "ENDOCRINO", "OBESIDAD Y NUTRI", "HEMODINAMIA",
                   "NEURORADIOLOGIA", "MEDICINA DEL DOLOR", "ENDOCRINOLOGIA", "UTI ADULTO"))

# Adult surgical specialties (from sheets 2 and 4)
ad_quirurgicas <- up(c("GINECOLOGIA Y OBSTETRICIA", "TRAUMATOLOGIA Y ORTOPEDIA", "CX GENERAL",
                       "OTORRINOLARINGOLOGIA", "GINECOOBST", "UROLOG", "UROLOGIA", "TRAUMATO",
                       "TRA. HOMBRO", "GINECOLOGIA ONCOLOGICA", "TRA. RODILLA", "TRAUMATOLOGIA RODILLA",
                       "TRA. COLUMNA", "TRAUMATOLOGIA MANO", "TRAU Y ORTOP", "TRA. MANO",
                       "TRAUMATOLOGIA ADULTO", "TRA. TOB PIE", "CX UROLOGICA", "CX ONCOLOG",
                       "CIRUGIA MENOR", "CIRUGIA GENERAL", "CX VASCULAR", "NEUROCIRUGIA",
                       "CX COLOPROCT", "CX PL RECON", "CX DIGESTIVA", "CX DE TORAX", "GINECOLOGIA",
                       "ABDOMINAL", "CX CABEZA Y CUELLO", "CX CARVAS", "OBSTETRICIA", "PROCTOLOGIA",
                       "UROLOGICA", "TORAXICA", "COLOPROC", "CARDIOVASCULAR", "CABEZA Y CUELL",
                       "OTRAS CIRUGIAS", "PLAS Y REP", "CX PLASTICA RECONSTRUCTIVA", "NEUROCIRUGIA CRANEO"))

# Adult other specialties (from sheets 2 and 5)
ad_otras_especialidades <- up(c("DERMATOLOGIA", "DERMATO", "TEGUMENTOS", "PSIQUIATRIA ADULTOS", 
                                "OFTALMO", "GES"))

# Adult telemedicine
ad_tele <- up(c("TELE NEUROLOGIA ADULTO", "TELE MEDICINA GENERAL", "TELE UROLOGIA", 
                "TELE GINECOLOGIA Y OBSTETRICIA", "TELE PSIQUIATRIA ADULTOS", 
                "TELE TRAUMATOLOGIA Y ORTOPEDIA", "TELE MEDICINA INTERNA"))

# Adult exams and procedures
ad_examenes_procedimientos <- up(c("ECOGINECOL", "PROC ENFERMERIA", "VIDEO DIGEST", "QUIMIOT",
                                   "ECOCARDIO AD", "TEST ESF ADU", "LAB CLINICO", "ELECTROCARDIOGRAMA",
                                   "PROCEDIMIENTOS DERMATOLOGIA", "RAYOS", "VACUNAT", "CARDIO HOLTER PA",
                                   "ECOTOMOGRAFIA", "RES MAGNET", "IMPLANTOLOGIA", "LCAR ELC REP",
                                   "PROCEDIMIENTOS CIRUGIA"))

# Other professions
ad_otras_profesiones <- up(c("FISIOLOGIA FISICA Y REHABILITA", "TERAPIA OCUPACIONAL", "PSICO ADUL", 
                             "NUTRICIONIST"))

# ULTRA-FAST CLASSIFICATION
clasificar_especialidades_rapido <- function(especprof) {
  espec_upper <- str_to_upper(str_trim(especprof))
  resultado <- rep("Adulto-otras especialidades", length(especprof))
  
  # Flag NAs
  na_mask <- is.na(especprof) | espec_upper == ""
  resultado[na_mask] <- "NA"
  
  procesar_mask <- !na_mask
  
  # Pre-compile all lookups as logical vectors (very fast)
  espec_procesar <- espec_upper[procesar_mask]
  idx_procesar <- which(procesar_mask)
  
  # Vectorized masks for each category
  ped_gen_mask <- espec_procesar %in% ped_general
  ped_int_mask <- espec_procesar %in% ped_interna
  ped_quir_mask <- espec_procesar %in% ped_quirurgicas
  ped_otras_mask <- espec_procesar %in% ped_otras_especialidades
  ped_tele_mask <- espec_procesar %in% ped_tele
  
  ad_gen_mask <- espec_procesar %in% ad_general
  ad_int_mask <- espec_procesar %in% ad_interna
  ad_quir_mask <- espec_procesar %in% ad_quirurgicas
  ad_otras_mask <- espec_procesar %in% ad_otras_especialidades
  ad_tele_mask <- espec_procesar %in% ad_tele
  ad_exam_mask <- espec_procesar %in% ad_examenes_procedimientos
  ad_prof_mask <- espec_procesar %in% ad_otras_profesiones
  
  # Assign categories (in priority order)
  resultado[idx_procesar][ped_gen_mask] <- "Pediatrico-general"
  resultado[idx_procesar][ped_int_mask] <- "Pediatrico-interno"
  resultado[idx_procesar][ped_quir_mask] <- "Pediatrico-quirurgicas"
  resultado[idx_procesar][ped_otras_mask] <- "Pediatrico-otras especialidades"
  resultado[idx_procesar][ped_tele_mask] <- "Pediatrico-telemedicina"
  
  resultado[idx_procesar][ad_gen_mask] <- "Adulto-general"
  resultado[idx_procesar][ad_int_mask] <- "Adulto-interno"
  resultado[idx_procesar][ad_quir_mask] <- "Adulto-quirurgicas"
  resultado[idx_procesar][ad_otras_mask] <- "Adulto-otras especialidades"
  resultado[idx_procesar][ad_tele_mask] <- "Adulto-telemedicina"
  resultado[idx_procesar][ad_exam_mask] <- "Adulto-examenes y procedimientos"
  resultado[idx_procesar][ad_prof_mask] <- "Adulto-otras especialidades"
  
  # For unclassified entries, fall back to regex patterns
  no_clasificados <- resultado[idx_procesar] == "Adulto-otras especialidades"
  if(any(no_clasificados)) {
    espec_no_clasif <- espec_procesar[no_clasificados]
    idx_no_clasif <- idx_procesar[no_clasificados]
    
    # Pre-compiled patterns
    pat_tele <- regex("TELE", ignore_case = TRUE)
    pat_ped  <- regex("PEDIAT|INFANT|NIÑO|NINO", ignore_case = TRUE)
    pat_proc <- regex("EXAM|PROCED|TERAP|MUESTR|TOMA|ECOG|ECO|ELECTRO|TEST|LAB|RAYOS|VACUN|HOLTER", ignore_case = TRUE)
    
    tele_ped <- str_detect(espec_no_clasif, pat_tele) & str_detect(espec_no_clasif, pat_ped)
    tele_adulto <- str_detect(espec_no_clasif, pat_tele) & !tele_ped
    proc_ped <- str_detect(espec_no_clasif, pat_proc) & str_detect(espec_no_clasif, pat_ped)
    proc_adulto <- str_detect(espec_no_clasif, pat_proc) & !proc_ped
    solo_ped <- str_detect(espec_no_clasif, pat_ped) & !tele_ped & !proc_ped
    
    resultado[idx_no_clasif][tele_ped] <- "Pediatrico-telemedicina"
    resultado[idx_no_clasif][tele_adulto] <- "Adulto-telemedicina"
    resultado[idx_no_clasif][proc_ped] <- "Pediatrico-examenes y procedimientos"
    resultado[idx_no_clasif][proc_adulto] <- "Adulto-examenes y procedimientos"
    resultado[idx_no_clasif][solo_ped] <- "Pediatrico-otras especialidades"
  }
  
  return(resultado)
}

# APPLY FAST CLASSIFICATION
atencion_stgo$espec_grupo <- clasificar_especialidades_rapido(atencion_stgo$especprof)

# CHECK RESULTS
print("=== CLASSIFICATION RESULTS ===")
resultados <- table(atencion_stgo$espec_grupo, useNA = "always")
print(resultados)

# Check results
table(atencion_stgo$espec_grupo, useNA = "always")

# ==============================================================================
# PATIENT ANONYMIZATION
# ==============================================================================

# Anonymize outpatient dataset
setDT(atencion_stgo)

# Convert patient ID to character and create anonymized ID
atencion_stgo[, `:=`(
  paciente = as.character(paciente),
  id_paciente_anon = .GRP
), by = paciente]

# Remove original patient identifier
atencion_stgo[, paciente := NULL]

# Convert back to data.frame if needed
setDF(atencion_stgo)

# ==============================================================================
# CREATE THREE FACILITY GROUPS
# (Clinic + IntegraMédica with higher/lower proportion 
# of specialty and surgical visits)
# ==============================================================================

# Calculate percentage of specialty and surgical visits by facility
porcentaje_especialidades <- atencion_stgo %>%
  group_by(nombre_centro_medico) %>%
  summarise(
    total_atenciones = n(),
    atenciones_especialidades_quirurgicas = sum(
      espec_grupo %in% c(
        "Adulto-otras especialidades",
        "Pediatrico-otras especialidades",
        "Adulto-quirurgicas",
        "Pediatrico-quirurgicas"
      ),
      na.rm = TRUE
    ),
    porcentaje_especialidades = round(
      (atenciones_especialidades_quirurgicas / total_atenciones) * 100, 1
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(porcentaje_especialidades))

# Review percentages
print("=== SPECIALTY + SURGICAL VISITS SUMMARY ===")
print(porcentaje_especialidades)

# Merge percentages back into the main dataset
atencion_stgo <- atencion_stgo %>%
  left_join(
    porcentaje_especialidades %>%
      select(nombre_centro_medico, porcentaje_especialidades),
    by = "nombre_centro_medico"
  )

# Create facility groups
atencion_stgo <- atencion_stgo %>%
  mutate(
    grupo_centro = case_when(
      
      # Group 1: Clinics
      str_detect(nombre_centro_medico, "^Clinica_") ~ "Grupo 1: Clínica",
      
      # Group 2: Integramédica with ≥50% specialty + surgical visits
      porcentaje_especialidades >= 50 ~ "Grupo 2: Integramédica ≥50% especialidades/quirúrgicas",
      
      # Group 3: Integramédica with <50% specialty + surgical visits
      porcentaje_especialidades < 50 ~ "Grupo 3: Integramédica <50% especialidades/quirúrgicas",
      
      # Fallback (in case any facility does not meet the conditions above)
      TRUE ~ "Grupo 3: Integramédica <50% especialidades/quirúrgicas"
    ),
    grupo_centro = factor(
      grupo_centro,
      levels = c(
        "Grupo 1: Clínica",
        "Grupo 2: Integramédica ≥50% especialidades/quirúrgicas",
        "Grupo 3: Integramédica <50% especialidades/quirúrgicas"
      )
    )
  )

# Display facility-level details
cat("\n=== FACILITY GROUP DETAILS ===\n")

detalle_centros <- atencion_stgo %>%
  distinct(nombre_centro_medico, grupo_centro, porcentaje_especialidades) %>%
  arrange(grupo_centro, desc(porcentaje_especialidades))

print(detalle_centros)

# Summary counts by group
cat("\n=== GROUP SUMMARY ===\n")

resumen_grupos <- atencion_stgo %>%
  count(grupo_centro, name = "total_atenciones") %>%
  mutate(
    porcentaje = round(total_atenciones / sum(total_atenciones) * 100, 1)
  )

print(resumen_grupos)

# ==============================================================================
# EXCLUDE TELEMEDICINE AND UNUSED VARIABLES
# ==============================================================================

cat(
  "Records before excluding telemedicine and procedures:",
  nrow(atencion_stgo), "\n"
)

# Remove telemedicine and procedures
atencion_stgo <- atencion_stgo %>%
  filter(!str_detect(espec_grupo, "telemedicina")) %>%
  filter(!str_detect(espec_grupo, "examenes y procedimientos")) %>%
  select(
    -peso, -talla, -pulso, -pa_sistolica,
    -tension_diastolica, -tabaco, -comorbilidad,
    -edad, -edadmes, -edadia
  )

cat(
  "Records after excluding telemedicine and procedures:",
  nrow(atencion_stgo), "\n"
)

# ==============================================================================
# CLEAN DIAGNOSIS DATASET
# ==============================================================================

cat("Records before removing duplicates:", nrow(diag_stgo), "\n")

diag_stgo <- diag_stgo[!duplicated(diag_stgo), ]

cat("Records after removing duplicates:", nrow(diag_stgo), "\n")

# Convert diagnosis dataset to wide format (optimized with data.table)
setDT(diag_stgo)

# Create diagnosis order within each episode
diag_stgo[, diagnostico_num := 1:.N, by = episodio]

# Efficient wide transformation
diag2_stgo <- dcast(
  diag_stgo,
  episodio + documento + paciente + centro ~ diagnostico_num,
  value.var = "codigo_diagnostico_ybupa0k903",
  fun.aggregate = first,
  fill = NA
)

# Rename diagnosis columns
setnames(
  diag2_stgo,
  as.character(1:max(diag_stgo$diagnostico_num)),
  paste0("codigo_diag_", 1:max(diag_stgo$diagnostico_num))
)

# Remove unnecessary identifiers
diag2_stgo[, c("paciente", "centro") := NULL]

# Convert back to data.frame if needed
setDF(diag2_stgo)

# ==============================================================================
# FINAL MERGE
# ==============================================================================
# Set keys for fast join
setDT(atencion_stgo)
setDT(diag2_stgo)
setkey(atencion_stgo, episodio)
setkey(diag2_stgo, episodio)

# Fast join via data.table. One row per episode with at least one diagnosis:
# the first row of each episode (same result as group_by() + slice(1), with
# much less memory, so that it runs on a laptop).
df_stgo <- diag2_stgo[atencion_stgo]
rm(diag_stgo, diag2_stgo)
gc()
df_final_stgo <- unique(df_stgo[!is.na(codigo_diag_1)], by = "episodio")
setorder(df_final_stgo, episodio)
rm(df_stgo)
gc()

# ==============================================================================
# APPLY ICD-10 CLASSIFICATION
# ==============================================================================
clasificar_cie10_vectorizado <- function(codigos) {
  codigos_clean <- toupper(trimws(as.character(codigos)))
  
  # Initialize results
  resultados <- rep("Codigo_interno", length(codigos_clean))
  
  # Flag NAs and empty strings
  na_mask <- is.na(codigos_clean) | codigos_clean == ""
  resultados[na_mask] <- NA_character_
  
  # Flag GES codes
  ges_mask <- !na_mask & str_detect(codigos_clean, "^GES\\d+")
  resultados[ges_mask] <- "GES"
  
  # Process remaining codes
  procesar_mask <- !na_mask & !ges_mask
  codigos_procesar <- codigos_clean[procesar_mask]
  
  if (length(codigos_procesar) > 0) {
    letras <- substr(codigos_procesar, 1, 1)
    numeros_str <- substr(codigos_procesar, 2, 3)
    numeros <- as.numeric(numeros_str)
    
    # Vectorized classification
    clasif <- case_when(
      letras %in% c("A", "B") ~ "Enf_Infecciosas",
      letras == "C" ~ "Tumores",
      letras == "D" & !is.na(numeros) & numeros >= 0 & numeros <= 49 ~ "Tumores",
      letras == "D" ~ "Enf_Sangre",
      letras == "E" ~ "Endocrino_Metabolicas",
      letras == "F" ~ "Trastornos_Mentales",
      letras == "G" ~ "Enf_Sistema_Nervioso",
      letras == "H" & !is.na(numeros) & numeros >= 0 & numeros <= 59 ~ "Enf_Ojo",
      letras == "H" ~ "Enf_Oido",
      letras == "I" ~ "Enf_Cardiovasculares",
      letras == "J" ~ "Enf_Respiratorias",
      letras == "K" ~ "Enf_Digestivas",
      letras == "L" ~ "Enf_Piel",
      letras == "M" ~ "Enf_Osteomusculares",
      letras == "N" ~ "Enf_Genitourinarias",
      letras == "O" ~ "Embarazo_Parto",
      letras == "P" ~ "Afecciones_Perinatales",
      letras == "Q" ~ "Malformaciones_Congenitas",
      letras == "R" ~ "Sintomas_no_clasificados",
      letras %in% c("S", "T") ~ "Traumatismos_Envenenamientos",
      letras %in% c("V", "W", "X", "Y") ~ "Causas_Externas_morbilidad_mortalidad",
      letras == "Z" ~ "Factores_Salud",
      TRUE ~ "Codigo_interno"
    )
    
    resultados[procesar_mask] <- clasif
  }
  
  return(resultados)
}
# Apply across all diagnosis columns
setDT(df_final_stgo)

# Apply to every diagnosis column
diag_cols <- grep("^codigo_diag_", names(df_final_stgo), value = TRUE)
# Each distinct code is classified once and the result is mapped to all rows
# (same result, much faster)
for (col in diag_cols) {
  new_col <- paste0("clasif_", col)
  codigos_unicos <- unique(df_final_stgo[[col]])
  clasif_unicos  <- clasificar_cie10_vectorizado(codigos_unicos)
  df_final_stgo[, (new_col) := clasif_unicos[match(get(col), codigos_unicos)]]
}

# Save clean data
save(atencion_stgo, df_final_stgo, file = file.path(DIR_PROCESSED, "02_clean_stgo.RData"))

# ==============================================================================
# PREPARE DATA FOR TEMPORAL ANALYSIS
# ==============================================================================
# Long format for time series analysis
clasif_cols <- grep("^clasif_codigo_diag_", names(df_final_stgo), value = TRUE)

# Long format with data.table::melt (same rows and order as pivot_longer(),
# with much less memory)
id_cols <- c("edad_year", "edad_cat", "fecha_atencion", "espec_grupo", "grupo_centro")
df_long_diag <- df_final_stgo[, c(id_cols, clasif_cols), with = FALSE]
df_long_diag[, fila_ := .I]
df_long_diag <- melt(df_long_diag, id.vars = c(id_cols, "fila_"), measure.vars = clasif_cols,
                     variable.name = "diag_num", value.name = "clasificacion",
                     na.rm = TRUE, variable.factor = FALSE)
setorder(df_long_diag, fila_)
df_long_diag[, fila_ := NULL]
df_long_diag <- as_tibble(df_long_diag) %>%
  mutate(
    tipo_paciente = ifelse(edad_year < 15, "Niño", "Adulto"),
    grupo_edad = edad_cat,
    anio = year(fecha_atencion),
    mes = month(fecha_atencion)
  )

# Save long-format data
save(df_long_diag, file = file.path(DIR_PROCESSED, "02_diagnoses_long_stgo.RData"))
