# ==============================================================================
# functions/data_prep.R
# ==============================================================================
# Purpose:  preparation of the daily count series before the ITS models:
#           calendar variables and holidays, gaps in the series, missing
#           values (structural zeros and GAM imputation) and removal of
#           non-operational days.
# Used by:  05_prepare-series.R and 07_imputation.R
# ==============================================================================

# ==============================================================================
# CALENDAR VARIABLES AND HOLIDAYS
# ==============================================================================

# Adds year, month, weekday and a time index from the column `fecha`
agregar_variables_tiempo <- function(df) {
  df %>%
    mutate(
      fecha = as.Date(fecha),
      anio = year(fecha),
      
      mes = month(fecha),
      
      # month name and weekday labels in Spanish (internal factor levels)
      mes_nombre = month(fecha, label = TRUE, abbr = FALSE, locale = "es_ES.UTF-8"),
      
      dia_semana_num = wday(fecha, week_start = 1),
      dia_semana = factor(dia_semana_num,
                          levels = 1:7,
                          labels = c("Lun","Mar","Mié","Jue","Vie","Sáb","Dom")),
      
      # time index (days since the first date)
      tiempo = as.numeric(fecha - min(fecha)) + 1
    ) %>%
    dplyr::select(-dia_semana_num)
}

# Flags public holidays (1/0) from the `feriados_df` table
agregar_feriados <- function(df, feriados_df) {
  df %>%
    mutate(
      feriado = if_else(fecha %in% feriados_df$fecha, 1L, 0L)
    )
}

# ==============================================================================
# GAPS IN THE SERIES
# ==============================================================================

# Finds dates missing within the range of the series, prints a summary and
# returns the missing dates
detectar_huecos <- function(df, fecha_col = "fecha") {
  
  df <- df %>% mutate(fecha = as.Date(.data[[fecha_col]]))
  
  fechas_completas <- tibble(
    fecha = seq(min(df$fecha), max(df$fecha), by = "day")
  )
  
  faltantes <- fechas_completas %>%
    anti_join(df, by = "fecha")
  
  cat("Date range:",
      format(min(df$fecha)), "a", format(max(df$fecha)), "\n")
  cat("Expected days:", nrow(fechas_completas), "\n")
  cat("Observed days:", nrow(df), "\n")
  cat("Missing days:", nrow(faltantes), "\n\n")
  
  if (nrow(faltantes) > 0) {
    print(faltantes)
  } else {
    cat("No gaps in the series.\n")
  }
  
  return(faltantes)
}

# Describes the gaps found by detectar_huecos(): distribution by weekday,
# month, year and, optionally, holidays
analizar_huecos <- function(huecos, feriados_df = NULL) {
  
  if (nrow(huecos) == 0) {
    cat("No gaps to describe.\n")
    return(NULL)
  }
  
  huecos <- huecos %>% mutate(fecha = as.Date(fecha))
  
  huecos <- huecos %>%
    mutate(
      anio = lubridate::year(fecha),
      mes = lubridate::month(fecha),
      mes_nombre = lubridate::month(fecha, label = TRUE, abbr = FALSE, locale = "es_ES.UTF-8"),
      dia_semana_num = lubridate::wday(fecha, week_start = 1),
      dia_semana = factor(dia_semana_num,
                          labels = c("Lun","Mar","Mié","Jue","Vie","Sáb","Dom"))
    ) %>%
    dplyr::select(-dia_semana_num)
  
  if (!is.null(feriados_df)) {
    feriados_df <- feriados_df %>% mutate(fecha = as.Date(fecha))
    huecos <- huecos %>%
      mutate(feriado = if_else(fecha %in% feriados_df$fecha, 1, 0))
  }
  
  cat("By weekday:\n")
  print(huecos %>% count(dia_semana))
  cat("\n")
  
  cat("By month:\n")
  print(huecos %>% count(mes_nombre))
  cat("\n")
  
  cat("By year:\n")
  print(huecos %>% count(anio))
  cat("\n")
  
  if (!is.null(feriados_df)) {
    cat("On holidays:\n")
    print(huecos %>% count(feriado))
  }
  
  return(huecos)
}

# ==============================================================================
# MISSING VALUES
# ==============================================================================

# Hospital centers: missing values on Sundays and holidays are set to 0
# (non-operational days)
rellenar_domingo_feriado <- function(df, columnas_conteo) {
  
  df %>%
    mutate(
      es_domingo = if_else(dia_semana == "Dom", 1L, 0L)
    ) %>%
    mutate(
      across(
        all_of(columnas_conteo),
        ~ if_else( (es_domingo == 1 | feriado == 1) & is.na(.x), 0, .x )
      )
    ) %>%
    dplyr::select(-es_domingo)
}

# Outpatient centers: missing values on holidays are set to 0 (they open on
# Sundays)
rellenar_solo_feriados <- function(df, columnas_conteo) {
  df %>%
    mutate(
      feriado = if_else(is.na(feriado), 0L, feriado)
    ) %>%
    mutate(
      across(
        all_of(columnas_conteo),
        ~ if_else(feriado == 1L & is.na(.x), 0, .x)
      )
    )
}

# Imputes the remaining missing values with a quasi-Poisson GAM: smooth time
# trend (thin-plate spline) and a random effect of weekday. Predictions are
# truncated at 0 and rounded to integers.
imputar_gam <- function(df, vars_conteo) {
  
  df_imp <- df
  
  for (v in vars_conteo) {
    
    if (sum(is.na(df_imp[[v]])) == 0) next
    
    message("Imputing: ", v)
    
    mod <- mgcv::gam(
      formula = as.formula(paste0(v, " ~ s(tiempo, bs='tp') + s(dia_semana, bs='re')")),
      data = df_imp,
      family = quasipoisson(),
      method = "REML"
    )
    
    idx_na <- which(is.na(df_imp[[v]]))
    
    pred <- predict(
      mod,
      newdata = df_imp[idx_na, ],
      type = "response"
    )
    
    pred_clean <- pred %>%
      pmax(0) %>%
      round()
    
    df_imp[[v]][idx_na] <- pred_clean
  }
  
  return(df_imp)
}

# ==============================================================================
# NON-OPERATIONAL DAYS
# ==============================================================================

# Hospital centers: Sundays and holidays are dropped
limpiar_bupa <- function(df) {
  df %>%
    filter(
      dia_semana != "Dom",
      feriado == 0
    )
}

# Outpatient centers: holidays are dropped
limpiar_integra <- function(df) {
  df %>%
    filter(
      feriado == 0
    )
}
