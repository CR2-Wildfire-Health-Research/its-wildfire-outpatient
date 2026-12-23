# ==============================================================================
# 03_descriptive-cases.R
# ==============================================================================
# Purpose:  descriptive tables and figures of the consultations and their
#           diagnoses, by facility group (VR-HC, VR-OMC, MR-HC, MR-OMC high
#           complexity and MR-OMC standard): patient characteristics, years,
#           facilities, residence, specialties and ICD-10 chapters.
#           Consultation = one scheduled face-to-face outpatient visit
#           (episode), after the cleaning of 01 and 02.
# Requires: 00_settings.R, 01_clean-valpo.R and 02_clean-stgo.R
# Inputs:   data/processed/01_clean_valpo.RData and 02_clean_stgo.RData
# Outputs:  results/tables/03_descriptive-cases/   T1-T9 (.csv and .docx) and a
#                                                   .docx with all the tables
#           results/figures/03_descriptive-cases/  F1-F10
#           data/processed/03_paper_inputs.RData   daily consultations by age
#                                                   group and characteristics by
#                                                   facility group (paper tables
#                                                   S1 and S2, 09_paper-figures-tables.R)
# ==============================================================================

source("code/00_settings.R")

TAB_DIR <- out_dir(DIR_TABLES,  "03_descriptive-cases")
FIG_DIR <- out_dir(DIR_FIGURES, "03_descriptive-cases")

# ==============================================================================
# LABELS
# ==============================================================================

SERIES_LV <- unname(SERIES_LABELS)
COLS_ALL  <- c(SERIES_LV, "Total")

COL_SERIES <- setNames(c("#1F4E79", "#5DADE2", "#7E5109", "#B9770E", "#F0B27A"), SERIES_LV)

AGE_LV <- c("0\u20135 years", "6\u201314 years", "15\u201359 years", "60 years or more")
AGE_FROM_ES <- c("Infancia (0-5 a\u00f1os)" = AGE_LV[1], "Ni\u00f1ez (6-14 a\u00f1os)" = AGE_LV[2],
                 "Adultez (15-59 a\u00f1os)" = AGE_LV[3], "Vejez (60+ a\u00f1os)" = AGE_LV[4])

SPECIALTY_FROM_ES <- c(
  "Adulto-general"                  = "Adult: general medicine",
  "Adulto-interno"                  = "Adult: internal medicine",
  "Adulto-quirurgicas"              = "Adult: surgical specialties",
  "Adulto-otras especialidades"     = "Adult: other specialties",
  "Pediatrico-general"              = "Pediatric: general medicine",
  "Pediatrico-interno"              = "Pediatric: internal medicine",
  "Pediatrico-quirurgicas"          = "Pediatric: surgical specialties",
  "Pediatrico-otras especialidades" = "Pediatric: other specialties"
)
SPECIALTY_LV <- c(unname(SPECIALTY_FROM_ES), "Missing")

REGION_FROM_ES <- c("Regi\u00f3n de Valpara\u00edso"             = "Valpara\u00edso Region",
                    "Regi\u00f3n Metropolitana de Santiago" = "Metropolitan Region",
                    "Otras regiones"                         = "Other regions")
REGION_LV <- c(unname(REGION_FROM_ES), "Missing")

INSURANCE_LV <- c("FONASA (public)", "ISAPRE (private)", "Other", "Missing")
SEX_LV       <- c("Women", "Men", "Other or missing")
LEAVE_LV     <- c("Yes", "No", "Missing")

ICD10_LABELS <- c(
  Enf_Infecciosas                       = "Infectious diseases (A\u2013B)",
  Tumores                               = "Neoplasms (C00\u2013D49)",
  Enf_Sangre                            = "Blood and immune (D50\u2013D89)",
  Endocrino_Metabolicas                 = "Endocrine and metabolic (E)",
  Trastornos_Mentales                   = "Mental disorders (F)",
  Enf_Sistema_Nervioso                  = "Nervous system (G)",
  Enf_Ojo                               = "Eye (H00\u2013H59)",
  Enf_Oido                              = "Ear (H60\u2013H95)",
  Enf_Cardiovasculares                  = "Circulatory system (I)",
  Enf_Respiratorias                     = "Respiratory system (J)",
  Enf_Digestivas                        = "Digestive system (K)",
  Enf_Piel                              = "Skin (L)",
  Enf_Osteomusculares                   = "Musculoskeletal (M)",
  Enf_Genitourinarias                   = "Genitourinary (N)",
  Embarazo_Parto                        = "Pregnancy and childbirth (O)",
  Afecciones_Perinatales                = "Perinatal conditions (P)",
  Malformaciones_Congenitas             = "Congenital malformations (Q)",
  Sintomas_no_clasificados              = "Symptoms and signs (R)",
  Traumatismos_Envenenamientos          = "Injury and poisoning (S\u2013T)",
  Causas_Externas_morbilidad_mortalidad = "External causes (V\u2013Y)",
  Factores_Salud                        = "Factors influencing health (Z)",
  GES                                   = "GES codes",
  Codigo_interno                        = "Internal codes"
)

# ICD-10 chapter of each code (same rules as 02_clean-stgo.R)
classify_icd10 <- function(codes) {
  x   <- toupper(trimws(as.character(codes)))
  out <- rep("Codigo_interno", length(x))
  na  <- is.na(x) | x == ""
  out[na] <- NA_character_
  ges <- !na & str_detect(x, "^GES\\d+")
  out[ges] <- "GES"
  k <- !na & !ges
  l <- substr(x[k], 1, 1)
  n <- suppressWarnings(as.numeric(substr(x[k], 2, 3)))
  out[k] <- case_when(
    l %in% c("A", "B") ~ "Enf_Infecciosas",
    l == "C" ~ "Tumores",
    l == "D" & !is.na(n) & n <= 49 ~ "Tumores",
    l == "D" ~ "Enf_Sangre",
    l == "E" ~ "Endocrino_Metabolicas",
    l == "F" ~ "Trastornos_Mentales",
    l == "G" ~ "Enf_Sistema_Nervioso",
    l == "H" & !is.na(n) & n <= 59 ~ "Enf_Ojo",
    l == "H" ~ "Enf_Oido",
    l == "I" ~ "Enf_Cardiovasculares",
    l == "J" ~ "Enf_Respiratorias",
    l == "K" ~ "Enf_Digestivas",
    l == "L" ~ "Enf_Piel",
    l == "M" ~ "Enf_Osteomusculares",
    l == "N" ~ "Enf_Genitourinarias",
    l == "O" ~ "Embarazo_Parto",
    l == "P" ~ "Afecciones_Perinatales",
    l == "Q" ~ "Malformaciones_Congenitas",
    l == "R" ~ "Sintomas_no_clasificados",
    l %in% c("S", "T") ~ "Traumatismos_Envenenamientos",
    l %in% c("V", "W", "X", "Y") ~ "Causas_Externas_morbilidad_mortalidad",
    l == "Z" ~ "Factores_Salud",
    TRUE ~ "Codigo_interno"
  )
  out
}

# ==============================================================================
# DATA: ONE ROW PER CONSULTATION AND ONE ROW PER DIAGNOSIS
# ==============================================================================
# Only the variables used here are kept (as factors) to save memory.

# The group and patient vectors are built outside data.table's [ ] because the
# data have a column named "region" that would mask the argument.
series_of <- function(d, zone) {
  x <- if (zone == "valpo") d$nombre_centro_medico else as.character(d$grupo_centro)
  factor(SERIES_LABELS[classify_facility(x, zone)], levels = SERIES_LV)
}

std_cons <- function(d, zone, patient, facility_pct = NULL) {
  d <- as.data.table(d)
  series_v  <- series_of(d, zone)
  patient_v <- paste0(zone, "_", d[[patient]])
  pct_v     <- if (!is.null(facility_pct)) d[[facility_pct]] else NA_real_
  out <- d[, .(
    series    = series_v,
    facility  = nombre_centro_medico,
    patient   = patient_v,
    fecha     = as.Date(fecha_atencion),
    sex       = factor(fcase(sexo_paciente == "Mujer", SEX_LV[1], sexo_paciente == "Hombre", SEX_LV[2],
                             default = SEX_LV[3]), levels = SEX_LV),
    age       = edad_year,
    age_cat   = factor(unname(AGE_FROM_ES[edad_cat]), levels = AGE_LV),
    insurance = factor(fcase(prevision_cat == "FONASA", INSURANCE_LV[1], prevision_cat == "ISAPRE", INSURANCE_LV[2],
                             prevision_cat == "OTROS", INSURANCE_LV[3], default = INSURANCE_LV[4]),
                       levels = INSURANCE_LV),
    leave     = factor(fcase(licencia_medica == "SI", LEAVE_LV[1], licencia_medica == "NO", LEAVE_LV[2],
                             default = LEAVE_LV[3]), levels = LEAVE_LV),
    specialty = factor(fcoalesce(unname(SPECIALTY_FROM_ES[espec_grupo]), "Missing"), levels = SPECIALTY_LV),
    region_res = factor(fcoalesce(unname(REGION_FROM_ES[region_procedencia]), "Missing"), levels = REGION_LV),
    district  = comuna_paciente,
    pct_spec  = pct_v
  )]
  out
}

std_diag <- function(d, zone, patient) {
  d <- as.data.table(d)
  code_cols <- grep("^codigo_diag_[0-9]+$", names(d), value = TRUE)
  keep <- d[, c("episodio", code_cols), with = FALSE]
  series_v  <- series_of(d, zone)
  patient_v <- paste0(zone, "_", d[[patient]])
  keep[, `:=`(
    series    = series_v,
    patient   = patient_v,
    fecha     = as.Date(d$fecha_atencion),
    sex       = d$sexo_paciente == "Mujer",
    age       = d$edad_year,
    age_cat   = factor(unname(AGE_FROM_ES[d$edad_cat]), levels = AGE_LV),
    specialty = factor(fcoalesce(unname(SPECIALTY_FROM_ES[d$espec_grupo]), "Missing"), levels = SPECIALTY_LV)
  )]
  long <- melt(keep, measure.vars = code_cols, value.name = "code", na.rm = TRUE,
               variable.name = "diag_num", variable.factor = FALSE)
  long <- long[trimws(code) != ""]
  u <- unique(long$code)
  long[, chapter := classify_icd10(u)[match(code, u)]]
  long[, chapter := factor(unname(ICD10_LABELS[chapter]), levels = ICD10_LABELS)]
  long[, c("code") := NULL]
  long
}

load(file.path(DIR_PROCESSED, "01_clean_valpo.RData"))
cons_v <- std_cons(atencion_valpo, "valpo", "paciente")
diag_v <- std_diag(df_final_valpo, "valpo", "paciente")
rm(atencion_valpo, df_final_valpo); gc()

load(file.path(DIR_PROCESSED, "02_clean_stgo.RData"))
cons_s <- std_cons(atencion_stgo, "stgo", "id_paciente_anon", facility_pct = "porcentaje_especialidades")
diag_s <- std_diag(df_final_stgo, "stgo", "id_paciente_anon")
rm(atencion_stgo, df_final_stgo); gc()

cons <- rbindlist(list(cons_v, cons_s))
diag <- rbindlist(list(diag_v, diag_s))
rm(cons_v, cons_s, diag_v, diag_s); gc()

cons[, year := year(fecha)]
diag[, year := year(fecha)]

# --- Inputs of the paper tables S1 and S2 (09_paper-figures-tables.R) ---------
# Small aggregated files, so that 09 does not load the patient-level data.
# Age groups by the age of the patient: adult 15 years or more, pediatric 0-14.
paper_daily_age <- cons[, .(total     = .N,
                            adult     = sum(age >= 15, na.rm = TRUE),
                            pediatric = sum(age <  15, na.rm = TRUE)),
                        by = .(series, fecha)]
paper_chars <- cons[, .(consultations = .N,
                        patients      = uniqueN(patient),
                        age_mean      = mean(age, na.rm = TRUE),
                        age_sd        = sd(age, na.rm = TRUE),
                        adult         = sum(age >= 15, na.rm = TRUE),
                        pediatric     = sum(age <  15, na.rm = TRUE),
                        women         = sum(sex == SEX_LV[1]),
                        men           = sum(sex == SEX_LV[2]),
                        sex_other     = sum(sex == SEX_LV[3]),
                        fonasa        = sum(insurance == INSURANCE_LV[1]),
                        isapre        = sum(insurance == INSURANCE_LV[2]),
                        ins_other     = sum(insurance == INSURANCE_LV[3]),
                        ins_missing   = sum(insurance == INSURANCE_LV[4])),
                    by = series]
save(paper_daily_age, paper_chars, file = file.path(DIR_PROCESSED, "03_paper_inputs.RData"))
message("Saved: ", file.path(DIR_PROCESSED, "03_paper_inputs.RData"))

PERIOD   <- period_note(cons$fecha)
NOTE_CONS <- paste0(
  "Consultations: scheduled face-to-face outpatient consultations, after excluding telemedicine, ",
  "exams and procedures, duplicates and implausible ages."
)

# ==============================================================================
# TABLE HELPERS
# ==============================================================================

n_pct <- function(n, total, d = 1) paste0(fmt_n(n), " (", fmt_num(100 * n / total, d), ")")

# Long table (block, row, col, value) -> wide table with one column per col
wide_table <- function(long, cols) {
  rows <- long %>% distinct(block, row)
  df <- long %>%
    select(block, row, col, value) %>%
    pivot_wider(names_from = col, values_from = value, values_fill = "-")
  df <- rows %>% left_join(df, by = c("block", "row"))
  for (cc in setdiff(cols, names(df))) df[[cc]] <- "-"
  df %>% select(block, row, all_of(cols)) %>% mutate(across(everything(), as.character))
}

save_cases_table <- function(df, name, title, notes, first, second, widths_values) {
  vals <- names(df)[-(1:2)]
  save_table(list(df = df), TAB_DIR, name, title, c(notes, PERIOD),
             labels = c(block = first, row = second, setNames(vals, vals)),
             widths = c(1.5, 2.2, rep(widths_values, length(vals))))
}

# Categorical rows for every facility group and the total: "n (%)"
cat_block <- function(dt, var, block) {
  by_s <- dt[, .N, by = c("series", var)]
  tot  <- dt[, .N, by = var][, series := "Total"]
  all  <- rbind(by_s[, series := as.character(series)], tot, use.names = TRUE)
  all[, den := sum(N), by = series]
  all[, .(block = block, row = as.character(get(var)), col = series, value = n_pct(N, den),
          ord = as.integer(get(var)))][order(ord)][, ord := NULL][]
}

# ==============================================================================
# T1: CHARACTERISTICS OF THE CONSULTATIONS
# ==============================================================================

ov_stats <- quote(.(n = .N, patients = uniqueN(patient), age_m = mean(age, na.rm = TRUE),
                    age_sd = sd(age, na.rm = TRUE)))
ov <- rbind(cons[, eval(ov_stats), by = series][, series := as.character(series)][order(series)],
            cons[, eval(ov_stats)][, series := "Total"], use.names = TRUE)

t1_long <- bind_rows(
  tibble(block = "Consultations", row = "Total, n", col = ov$series, value = fmt_n(ov$n)),
  tibble(block = "Consultations", row = "Unique patients, n", col = ov$series, value = fmt_n(ov$patients)),
  tibble(block = "Consultations", row = "Consultations per patient, mean", col = ov$series,
         value = fmt_num(ov$n / ov$patients, 2)),
  tibble(block = "Age", row = "Years, mean (SD)", col = ov$series,
         value = paste0(fmt_num(ov$age_m), " (", fmt_num(ov$age_sd), ")")),
  cat_block(cons, "age_cat", "Age"),
  cat_block(cons, "sex", "Sex"),
  cat_block(cons, "insurance", "Health insurance"),
  cat_block(cons, "leave", "Medical leave"),
  cat_block(cons, "specialty", "Specialty group")
)
t1_long$row[t1_long$block != "Consultations" & t1_long$row != "Years, mean (SD)"] <-
  paste0(t1_long$row[t1_long$block != "Consultations" & t1_long$row != "Years, mean (SD)"], ", n (%)")

save_cases_table(
  wide_table(t1_long, COLS_ALL), "cases_T1_characteristics",
  "Table 1. Characteristics of the consultations, by facility group.",
  c(NOTE_CONS,
    "SD: standard deviation. %: column percentage. Unique patients are counted within each facility group.",
    NOTE_SERIES),
  "Variable", "Category", 1.08
)

# ==============================================================================
# T2: CONSULTATIONS BY YEAR
# ==============================================================================

t2_long <- cons[, .N, by = .(series, year)] %>%
  as_tibble() %>%
  mutate(series = as.character(series)) %>%
  bind_rows(cons[, .N, by = year] %>% as_tibble() %>% mutate(series = "Total")) %>%
  group_by(series) %>% mutate(den = sum(N)) %>% ungroup() %>%
  arrange(year) %>%
  transmute(block = "Year", row = as.character(year), col = series, value = n_pct(N, den))

save_cases_table(
  wide_table(t2_long, COLS_ALL), "cases_T2_year",
  "Table 2. Consultations by year and facility group.",
  c(NOTE_CONS, "Cell: n (% of the facility group). 2025: January and February only.", NOTE_SERIES),
  "", "Year", 1.08
)

# ==============================================================================
# T3: FACILITIES OF EACH GROUP
# ==============================================================================

SPEC_SURG <- c("Adult: surgical specialties", "Adult: other specialties",
               "Pediatric: surgical specialties", "Pediatric: other specialties")

t3 <- cons[, .(n = .N, patients = uniqueN(patient),
               pct_class = dplyr::first(pct_spec),
               pct_clean = 100 * mean(specialty %in% SPEC_SURG)), by = .(series, facility)]
t3[, pct := fcoalesce(pct_class, pct_clean)]
setorder(t3, series, -n)
t3_df <- t3 %>%
  as_tibble() %>%
  transmute(block = as.character(series), row = facility,
            Consultations = fmt_n(n), `Unique patients` = fmt_n(patients),
            `Specialty and surgical consultations, %` = fmt_num(pct, 1))

save_cases_table(
  t3_df, "cases_T3_facilities",
  "Table 3. Facilities of each group.",
  c(NOTE_CONS,
    paste0("Specialty and surgical consultations: % of consultations in surgical and other specialties, ",
           "the criterion that splits the Santiago outpatient centers into high complexity (\u2265 50%) and ",
           "standard (< 50%). In Santiago it is computed before excluding telemedicine and procedures (as ",
           "used for the grouping); in Valpara\u00edso, on the consultations of this table."),
    NOTE_SERIES),
  "Facility group", "Facility (anonymized code)", 1.6
)

# ==============================================================================
# T4: REGION OF RESIDENCE BY YEAR
# ==============================================================================

reg <- cons[, .N, by = .(series, region_res, year)]
reg_tot <- cons[, .N, by = .(series, region_res)][, year := "Total"]
reg <- rbind(reg[, year := as.character(year)], reg_tot, use.names = TRUE)
reg[, den := sum(N), by = .(series, year)]
setorder(reg, series, region_res)
t4_long <- reg %>%
  as_tibble() %>%
  transmute(block = as.character(series), row = as.character(region_res), col = year,
            value = n_pct(N, den))
t4 <- wide_table(t4_long, c(sort(unique(reg$year[reg$year != "Total"])), "Total"))

save_cases_table(
  t4, "cases_T4_residence_region",
  "Table 4. Region of residence of the patients, by facility group and year.",
  c(NOTE_CONS, "Cell: n (% of the consultations of the facility group in the year).", NOTE_SERIES),
  "Facility group", "Region of residence", 1.45
)

# ==============================================================================
# T5: DISTRICTS OF RESIDENCE (10 MOST FREQUENT PER GROUP)
# ==============================================================================

dis <- cons[!is.na(district), .N, by = .(series, district)]
dis[, den := sum(N), by = series]
setorder(dis, series, -N)
dis <- dis[, head(.SD, 10), by = series]
t5_df <- dis %>%
  as_tibble() %>%
  transmute(block = as.character(series), row = district,
            `Consultations, n (%)` = n_pct(N, den))

save_cases_table(
  t5_df, "cases_T5_residence_district",
  "Table 5. Ten most frequent districts (comunas) of residence, by facility group.",
  c(NOTE_CONS, "%: of the consultations of the facility group with a recorded district.", NOTE_SERIES),
  "Facility group", "District of residence", 1.8
)

# ==============================================================================
# T6: ICD-10 CHAPTERS OF THE DIAGNOSES
# ==============================================================================

t6_long <- cat_block(diag, "chapter", "ICD-10 chapter")
save_cases_table(
  wide_table(t6_long, COLS_ALL), "cases_T6_icd10_chapters",
  "Table 6. Diagnoses by ICD-10 chapter and facility group.",
  c(NOTE_CONS,
    paste0("Unit: diagnosis (a consultation can have several). Cell: n (% of the diagnoses of the ",
           "facility group). GES: codes of the Explicit Health Guarantees program; internal codes: codes ",
           "outside the ICD-10 format."),
    NOTE_SERIES),
  "", "ICD-10 chapter", 1.08
)

# ==============================================================================
# T7: NUMBER OF DIAGNOSES PER CONSULTATION
# ==============================================================================

per_ep <- diag[, .(k = .N), by = .(series, episodio)]
per_ep[, k_cat := factor(fifelse(k >= 5, "5 or more", as.character(k)),
                         levels = c("1", "2", "3", "4", "5 or more"))]
with_diag <- per_ep[, .N, by = series][, series := as.character(series)]
with_diag <- rbind(with_diag, data.table(series = "Total", N = sum(with_diag$N)))
all_cons  <- cons[, .N, by = series][, series := as.character(series)]
all_cons  <- rbind(all_cons, data.table(series = "Total", N = sum(all_cons$N)))
wd <- merge(with_diag, all_cons, by = "series", suffixes = c("_d", "_c"))

t7_long <- bind_rows(
  tibble(block = "Consultations with a diagnosis", row = "n (% of consultations)", col = wd$series,
         value = n_pct(wd$N_d, wd$N_c)),
  cat_block(per_ep, "k_cat", "Diagnoses per consultation") %>%
    mutate(row = paste0(row, ", n (%)"))
)
save_cases_table(
  wide_table(t7_long, COLS_ALL), "cases_T7_diagnoses_per_consultation",
  "Table 7. Number of diagnoses per consultation, by facility group.",
  c(NOTE_CONS, "%: of the consultations with at least one diagnosis, except in the first row.", NOTE_SERIES),
  "", "", 1.08
)

# ==============================================================================
# T8: CONSULTATIONS AND DIAGNOSES BY YEAR
# ==============================================================================

t8 <- merge(
  cons[, .(consultations = .N, patients = uniqueN(patient)), by = .(series, year)],
  diag[, .(diagnoses = .N, cons_diag = uniqueN(episodio)), by = .(series, year)],
  by = c("series", "year"), all.x = TRUE
)
setorder(t8, series, year)
t8_df <- t8 %>%
  as_tibble() %>%
  transmute(block = as.character(series), row = as.character(year),
            Consultations = fmt_n(consultations),
            `Consultations with a diagnosis` = fmt_n(cons_diag),
            Diagnoses = fmt_n(diagnoses),
            `Diagnoses per consultation with a diagnosis` = fmt_num(diagnoses / cons_diag, 2),
            `Unique patients` = fmt_n(patients),
            `Consultations per patient` = fmt_num(consultations / patients, 2))

save_cases_table(
  t8_df, "cases_T8_year_summary",
  "Table 8. Consultations, diagnoses and patients by year and facility group.",
  c(NOTE_CONS, "2025: January and February only.", NOTE_SERIES),
  "Facility group", "Year", 1.05
)

# ==============================================================================
# T9: PATIENTS BY ICD-10 CHAPTER
# ==============================================================================

diag[, zone := fifelse(str_detect(as.character(series), "^VR"), "Valpara\u00edso Region (VR)",
                       "Metropolitan Region (MR)")]
t9 <- diag[, .(n = .N, age_m = mean(age, na.rm = TRUE), age_sd = sd(age, na.rm = TRUE),
               women = 100 * mean(sex, na.rm = TRUE), patients = uniqueN(patient)),
           by = .(zone, chapter)]
t9[, zone := factor(zone, levels = c("Valpara\u00edso Region (VR)", "Metropolitan Region (MR)"))]
setorder(t9, zone, chapter)
t9_df <- t9 %>%
  as_tibble() %>%
  transmute(block = as.character(zone), row = as.character(chapter),
            Diagnoses = fmt_n(n),
            `Age, mean (SD)` = paste0(fmt_num(age_m), " (", fmt_num(age_sd), ")"),
            `Women, %` = fmt_num(women, 1),
            `Unique patients` = fmt_n(patients))

save_cases_table(
  t9_df, "cases_T9_icd10_patients",
  "Table 9. Age, sex and patients by ICD-10 chapter and zone.",
  c(NOTE_CONS, "Unit: diagnosis. Unique patients are counted within each chapter and zone.", NOTE_SERIES),
  "Zone", "ICD-10 chapter", 1.45
)

save_all_tables(TAB_DIR, "cases_tables")

# ==============================================================================
# FIGURES
# ==============================================================================

SUBTITLE <- "Valpara\u00edso Region (VR) and Metropolitan Region (MR)"
cap <- function(...) paste(c(..., NOTE_CONS, PERIOD), collapse = "\n")
pct_axis <- function(x) paste0(fmt_num(x, 0), "%")

# --- F1: consultations by year ------------------------------------------------
f1 <- cons[, .N, by = .(series, year)][, year := factor(year)]
p1 <- ggplot(f1, aes(x = year, y = N, fill = series)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = fmt_n(N)), vjust = -0.4, size = 2.6, color = "grey20") +
  facet_wrap(~ series, scales = "free_y", nrow = 1) +
  scale_fill_manual(values = COL_SERIES, guide = "none") +
  scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Consultations by year", subtitle = SUBTITLE, x = NULL, y = "Consultations",
       caption = cap("2025: January and February only.")) +
  theme_cr2() + theme(panel.grid.major.x = element_blank())
save_fig(p1, FIG_DIR, "cases_F1_year", width = 12, height = 4.5)

# --- F2: age and sex pyramid --------------------------------------------------
f2 <- cons[sex != "Other or missing" & !is.na(age),
           .N, by = .(series, sex, band = pmin(floor(age / 5) * 5, 90))]
f2[, pct := 100 * N / sum(N), by = series]
f2[, pct := fifelse(sex == "Women", -pct, pct)]
f2[, band_lbl := factor(fifelse(band == 90, "90+", paste0(band, "\u2013", band + 4)),
                        levels = c(paste0(seq(0, 85, 5), "\u2013", seq(4, 89, 5)), "90+"))]
p2 <- ggplot(f2, aes(x = pct, y = band_lbl, fill = sex)) +
  geom_col(width = 0.9) +
  geom_vline(xintercept = 0, color = "grey30", linewidth = 0.3) +
  facet_wrap(~ series, nrow = 1) +
  scale_fill_manual(values = c(Women = "#C0392B", Men = "#2E86C1"), name = NULL) +
  scale_x_continuous(labels = function(x) paste0(fmt_num(abs(x), 0), "%")) +
  labs(title = "Consultations by age and sex", subtitle = SUBTITLE,
       x = "% of the consultations of the facility group", y = "Age (years)",
       caption = cap("Consultations with sex recorded as woman or man.")) +
  theme_cr2() + theme(axis.text.y = element_text(size = 6.5))
save_fig(p2, FIG_DIR, "cases_F2_age_sex_pyramid", width = 13, height = 6)

# --- F3: age distribution -----------------------------------------------------
f3 <- cons[!is.na(age), .N, by = .(series, age = pmin(age, 100))]
f3[, pct := 100 * N / sum(N), by = series]
p3 <- ggplot(f3, aes(x = age, y = pct, fill = series)) +
  geom_col(width = 1) +
  facet_wrap(~ series, nrow = 1) +
  scale_fill_manual(values = COL_SERIES, guide = "none") +
  scale_x_continuous(breaks = seq(0, 100, 20)) +
  scale_y_continuous(labels = function(x) paste0(fmt_num(x, 1), "%")) +
  labs(title = "Age distribution of the consultations", subtitle = SUBTITLE,
       x = "Age (years; 100 = 100 or more)", y = "% of the consultations",
       caption = cap()) +
  theme_cr2()
save_fig(p3, FIG_DIR, "cases_F3_age_distribution", width = 13, height = 4.5)

# --- F4: specialty groups -----------------------------------------------------
share_plot <- function(d, var, title, palette, file, height = 5, xlab = "% of the consultations") {
  d <- d[, .N, by = c("series", var)]
  d[, pct := 100 * N / sum(N), by = series]
  setnames(d, var, "cat")
  p <- ggplot(d, aes(x = pct, y = fct_rev_safe(cat), fill = cat)) +
    geom_col(width = 0.75) +
    geom_text(aes(label = fmt_num(pct, 1)), hjust = -0.15, size = 2.4, color = "grey20") +
    facet_wrap(~ series, nrow = 1) +
    scale_fill_manual(values = palette, guide = "none") +
    scale_x_continuous(labels = pct_axis, expand = expansion(mult = c(0, 0.2))) +
    labs(title = title, subtitle = SUBTITLE, x = xlab, y = NULL, caption = cap()) +
    theme_cr2() + theme(panel.grid.major.y = element_blank())
  save_fig(p, FIG_DIR, file, width = 14, height = height)
}
fct_rev_safe <- function(f) factor(f, levels = rev(levels(droplevels(f))))

share_plot(cons, "specialty", "Consultations by specialty group",
           setNames(c("#1F4E79", "#2E86C1", "#85C1E9", "#AEB6BF",
                      "#7E5109", "#B9770E", "#F0B27A", "#E5E7E9", "#D5D8DC"), SPECIALTY_LV),
           "cases_F4_specialty", height = 5)

# --- F5: health insurance -----------------------------------------------------
share_plot(cons, "insurance", "Consultations by health insurance",
           setNames(c("#2E86C1", "#C0392B", "#7F7F7F", "#D5D8DC"), INSURANCE_LV),
           "cases_F5_insurance", height = 3.8)

# --- F6: region of residence by year ------------------------------------------
f6 <- cons[, .N, by = .(series, year, region_res)]
f6[, pct := 100 * N / sum(N), by = .(series, year)]
p6 <- ggplot(f6, aes(x = factor(year), y = pct, fill = region_res)) +
  geom_col(width = 0.7) +
  facet_wrap(~ series, nrow = 1) +
  scale_fill_manual(values = setNames(c("#2E86C1", "#B9770E", "#7F7F7F", "#D5D8DC"), REGION_LV),
                    name = NULL) +
  scale_y_continuous(labels = pct_axis, expand = expansion(mult = c(0, 0.02))) +
  labs(title = "Region of residence of the patients by year", subtitle = SUBTITLE,
       x = NULL, y = "% of the consultations", caption = cap("2025: January and February only.")) +
  theme_cr2() + theme(panel.grid.major.x = element_blank())
save_fig(p6, FIG_DIR, "cases_F6_residence_region", width = 12, height = 5)

# --- F7: ICD-10 chapters ------------------------------------------------------
f7 <- diag[, .N, by = .(series, chapter)]
f7[, pct := 100 * N / sum(N), by = series]
p7 <- ggplot(f7, aes(x = pct, y = fct_rev_safe(chapter),
                     fill = chapter %in% c(ICD10_LABELS[["Enf_Respiratorias"]],
                                           ICD10_LABELS[["Enf_Cardiovasculares"]]))) +
  geom_col(width = 0.75) +
  geom_text(aes(label = fmt_num(pct, 1)), hjust = -0.15, size = 2.2, color = "grey20") +
  facet_wrap(~ series, nrow = 1) +
  scale_fill_manual(values = c(`TRUE` = "#C0392B", `FALSE` = "#7F7F7F"), guide = "none") +
  scale_x_continuous(labels = pct_axis, expand = expansion(mult = c(0, 0.22))) +
  labs(title = "Diagnoses by ICD-10 chapter", subtitle = SUBTITLE,
       x = "% of the diagnoses", y = NULL,
       caption = cap("Unit: diagnosis. Red: respiratory and circulatory chapters (outcomes of the ITS).")) +
  theme_cr2() + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 7))
save_fig(p7, FIG_DIR, "cases_F7_icd10_chapters", width = 14, height = 7)

# --- F8: ICD-10 chapters by age group -----------------------------------------
top8 <- diag[, .N, by = chapter][order(-N)][1:8, as.character(chapter)]
f8 <- diag[!is.na(age_cat), .N, by = .(zone, age_cat,
                                       chap = fifelse(as.character(chapter) %in% top8,
                                                      as.character(chapter), "Other chapters"))]
f8[, chap := factor(chap, levels = c(top8, "Other chapters"))]
f8[, pct := 100 * N / sum(N), by = .(zone, age_cat)]
p8 <- ggplot(f8, aes(x = age_cat, y = pct, fill = chap)) +
  geom_col(width = 0.7) +
  facet_wrap(~ zone) +
  scale_fill_manual(values = setNames(c("#1F4E79", "#2E86C1", "#85C1E9", "#C0392B", "#F1948A",
                                        "#7E5109", "#B9770E", "#F0B27A", "#D5D8DC"),
                                      c(top8, "Other chapters")), name = NULL) +
  scale_y_continuous(labels = pct_axis, expand = expansion(mult = c(0, 0.02))) +
  guides(fill = guide_legend(ncol = 3)) +
  labs(title = "ICD-10 chapters of the diagnoses by age group", subtitle = SUBTITLE,
       x = NULL, y = "% of the diagnoses of the age group",
       caption = cap("Unit: diagnosis. The eight most frequent chapters overall are shown.")) +
  theme_cr2() + theme(panel.grid.major.x = element_blank())
save_fig(p8, FIG_DIR, "cases_F8_icd10_age", width = 11, height = 6.5)

# --- F9: diagnoses per consultation -------------------------------------------
f9 <- per_ep[, .N, by = .(series, k_cat)]
f9[, pct := 100 * N / sum(N), by = series]
p9 <- ggplot(f9, aes(x = k_cat, y = pct, fill = series)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = fmt_num(pct, 1)), vjust = -0.4, size = 2.5, color = "grey20") +
  facet_wrap(~ series, nrow = 1) +
  scale_fill_manual(values = COL_SERIES, guide = "none") +
  scale_y_continuous(labels = pct_axis, expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Number of diagnoses per consultation", subtitle = SUBTITLE,
       x = "Diagnoses", y = "% of the consultations with a diagnosis", caption = cap()) +
  theme_cr2() + theme(panel.grid.major.x = element_blank())
save_fig(p9, FIG_DIR, "cases_F9_diagnoses_per_consultation", width = 12, height = 4.5)

# --- F10: respiratory and circulatory diagnoses by specialty group ------------
resp_circ <- c(ICD10_LABELS[["Enf_Respiratorias"]], ICD10_LABELS[["Enf_Cardiovasculares"]])
f10 <- diag[chapter %in% resp_circ & specialty != "Missing",
            .N, by = .(specialty, chapter, month = floor_date(fecha, "month"))]
f10[, chapter := droplevels(chapter)]
p10 <- ggplot(f10, aes(x = month, y = N, color = chapter)) +
  event_line() +
  geom_line(linewidth = 0.6) +
  geom_point(size = 0.8) +
  facet_wrap(~ specialty, scales = "free_y", ncol = 4) +
  scale_color_manual(values = setNames(c("#2E86C1", "#C0392B"), resp_circ), name = NULL) +
  scale_x_date(labels = lab_month,
               breaks = function(l) seq(floor_date(l[1], "year"), l[2], by = "6 months"),
               expand = expansion(mult = 0.02)) +
  scale_y_continuous(labels = label_comma(), limits = c(0, NA)) +
  labs(title = "Monthly respiratory and circulatory diagnoses by specialty group",
       subtitle = paste0(SUBTITLE, ", all facility groups"),
       x = NULL, y = "Diagnoses per month",
       caption = cap(paste0("Unit: diagnosis. ", CAPTION_EVENT))) +
  theme_cr2()
save_fig(p10, FIG_DIR, "cases_F10_resp_circ_specialty", width = 14, height = 6.5)
