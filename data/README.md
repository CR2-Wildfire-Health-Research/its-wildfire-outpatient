# Data

The healthcare data are confidential records of a private healthcare network and are not shared. The PM2.5 series are public and are included. The code expects the files below; the other folders are created by the scripts.

```text
data/
├── raw/         input files (below)
├── processed/   created by 01-07
└── output/      ITS model results created by 08_its.R
```

## Files in `raw/`

The pipeline can start from the patient-level records (scripts 01-04 build the daily counts) or directly from the daily count files (it starts at 05_prepare-series.R).

### Patient-level records (scripts 01-04)

The facility codes of the original extraction were replaced by anonymized labels (`Clinica_01`, `CentroMedico_01`...) before the analysis, with a private script that is not shared.

**`df_pacientes_anon.csv`**: one row per scheduled outpatient consultation, January 2023 to February 2025 (about 8.75 million rows). Main columns: `episodio`, `fecha_atencion`, `region`, `centro` and `nombre_centro_medico` (anonymized facility codes, e.g. `Clinica_01`, `CentroMedico_01`), `centro_medico`, `fecha_nacimiento_paciente`, `edad`, `sexo_paciente`, `prevision`, `especprof` (specialty), `motivo_consulta`, `licencia_medica`, `comuna_paciente` and the anonymized patient identifier.

**`df_diagnostico_anon.csv`**: ICD-10 diagnoses of the consultations (`episodio`, `documento`, `paciente`, `centro`, `codigo_diagnostico_ybupa0k903`), one row per diagnosis.

**`especialidades_agrupadas.xlsx`**: classification of specialties into general medicine, internal medicine, surgical specialties, other specialties, telemedicine and procedures, with the sheets "Pediatría", "Adultos general", "(A) medicina interna", "(A) especialidades quirúrgicas" and "(A) otras especialidades".

### Daily counts (script 05 onwards, when 01-04 are not run)

**`valpo_cont.RData`**: daily counts of the Valparaíso Region, with two data frames:

- `conteo_diario_atenciones`: consultations per facility and day. Columns `fecha_atencion`, `nombre_centro_medico`, `total_atenciones`, `anio`, `mes`, `dia_semana`, `semana` and the counts by age and specialty group: `pediatrico_general`, `pediatrico_interno`, `pediatrico_quirurgicas`, `pediatrico_otras`, `adulto_general`, `adulto_interno`, `adulto_quirurgicas` and `adulto_otras`.
- `conteo_diario_diagnosticos`: consultations with a respiratory (ICD-10 chapter X) or circulatory (chapter IX) diagnosis per facility and day. Columns `fecha_atencion`, `nombre_centro_medico`, `total_diagnosticos`, the same calendar columns and `pediatria_respiratorio`, `pediatria_cardiovascular`, `adulto_respiratorio` and `adulto_cardiovascular`.

**`stgo_cont.RData`**: the same two data frames for the Metropolitan Region, with the facility group in `grupo_centro` instead of `nombre_centro_medico`.

Days without records are missing (`NA`); `04_daily-counts.R` writes its output in the same format. Facilities are assigned to their group by `classify_facility()` in `code/00_settings.R`: in Valparaíso, names starting with "Clínica" (or the code `Clinica_01`) are the hospital center and names containing "Integra" (or the code `CentroMedico_01`) the outpatient center; in Santiago, groups starting with "Grupo 1", "Grupo 2" and "Grupo 3" are the hospital centers, the high-complexity and the standard outpatient centers.

### Both cases

**`feriados.csv`**: Chilean public holidays, with a column `fecha` (`yyyy-mm-dd`).

### PM2.5 (script 09, public data, included in the repository)

**`pm25_vina.csv`** and **`pm25_santiago.csv`**: daily PM2.5 concentration (µg/m³) from the National Air Quality Information System (SINCA, https://sinca.mma.gob.cl), stations Viña del Mar (Valparaíso Region) and Parque O'Higgins (Santiago, Metropolitan Region). SINCA export format: `FECHA (YYMMDD)`, `HORA (HHMM)`, `Registros validados`, `Registros preliminares` and `Registros no validados`, separated by `;` with decimal comma. Script 09 uses the validated value and, when missing, the preliminary and then the non-validated value.
