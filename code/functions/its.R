# ==============================================================================
# functions/its.R
# ==============================================================================
# Purpose:  interrupted time series (ITS) model for one daily count series.
#           Negative binomial regression with a linear trend, day of the week,
#           month, a pulse indicator (days 0-6 after the event) and a post
#           indicator (days 0-30). Robust standard errors: Newey-West (lag 7).
#           The counterfactual sets pulse = post = 0. The 95% CI of the
#           cumulative impact comes from 2,000 parametric simulations of the
#           coefficients.
# Used by:  08_its.R
# ==============================================================================

# Arguments
#   df                daily series of one facility group (with fecha, tiempo,
#                     dia_semana, mes, feriado and the count variables)
#   variable          name of the count variable
#   fecha_evento      first day of the event
#   eliminar_domingos TRUE for hospital centers (closed on Sundays and
#                     holidays), FALSE for outpatient centers (holidays only)
# Value: list with the model data (data), the model (modelo), the pulse and
#   post coefficients (tabla_coef) and the cumulative impact over 7 and 31 days
#   (impacto). The fitted values and the counterfactual, with their 95% CI,
#   are columns of data (pred_obs*, pred_cf*); the figures are drawn in
#   08_its.R.
its_nb <- function(df,
                   variable,
                   fecha_evento,
                   eliminar_domingos = TRUE) {
  
  df2 <- df %>% arrange(fecha)
  
  # --- Days without care ------------------------------------------------------
  if (eliminar_domingos) {
    df2 <- df2 %>% filter(!(dia_semana == "Dom" | feriado == 1))
  } else {
    df2 <- df2 %>% filter(feriado == 0)
  }
  
  # --- Event windows: pulse = days 0-6, post = days 0-30 ----------------------
  fecha_evento    <- as.Date(fecha_evento)
  fecha_pulse_fin <- fecha_evento + 6
  fecha_post_fin  <- fecha_evento + 30
  
  # --- ITS variables (no change in slope) -------------------------------------
  df2 <- df2 %>%
    mutate(
      tiempo_c = tiempo - min(tiempo),
      
      pulse = if_else(
        fecha >= fecha_evento & fecha <= fecha_pulse_fin,
        1L, 0L
      ),
      
      post = if_else(
        fecha >= fecha_evento & fecha <= fecha_post_fin,
        1L, 0L
      ),
      
      dia_sem = factor(dia_semana),
      mes_fac = factor(mes)
    )
  
  # --- Negative binomial model with Newey-West errors (lag 7) -----------------
  formu <- as.formula(
    paste0(variable, " ~ tiempo_c + pulse + post + dia_sem + mes_fac")
  )
  
  mod <- MASS::glm.nb(formu, data = df2)
  vc  <- sandwich::NeweyWest(mod, lag = 7,
                             prewhite = FALSE, adjust = TRUE)
  
  X      <- model.matrix(formu, df2)
  beta   <- coef(mod)
  se_rob <- sqrt(diag(vc))
  
  # --- Fitted values with 95% CI (delta method, Newey-West covariance) --------
  # The CI of each day uses the variance of its linear predictor, x' V x, so
  # it reflects the uncertainty of all the coefficients on that day.
  lin_pred <- drop(X %*% beta)
  se_fit   <- sqrt(rowSums((X %*% vc) * X))
  
  df2$pred_obs      <- exp(lin_pred)
  df2$pred_obs_low  <- exp(lin_pred - 1.96 * se_fit)
  df2$pred_obs_high <- exp(lin_pred + 1.96 * se_fit)
  
  # --- Counterfactual (pulse = post = 0), shown from the event onwards --------
  df_cf  <- df2 %>% mutate(pulse = 0, post = 0)
  X_cf   <- model.matrix(formu, df_cf)
  lin_cf <- drop(X_cf %*% beta)
  se_cf  <- sqrt(rowSums((X_cf %*% vc) * X_cf))
  
  df2$pred_cf      <- exp(lin_cf)
  df2$pred_cf_low  <- exp(lin_cf - 1.96 * se_cf)
  df2$pred_cf_high <- exp(lin_cf + 1.96 * se_cf)
  
  df2 <- df2 %>%
    mutate(
      pred_cf      = if_else(fecha < fecha_evento, NA_real_, pred_cf),
      pred_cf_low  = if_else(fecha < fecha_evento, NA_real_, pred_cf_low),
      pred_cf_high = if_else(fecha < fecha_evento, NA_real_, pred_cf_high)
    )
  
  # --- Cumulative impact (fitted minus counterfactual) ------------------------
  idx_7 <- which(df2$fecha >= fecha_evento &
                   df2$fecha <= fecha_pulse_fin)
  
  idx_30 <- which(df2$fecha >= fecha_evento &
                    df2$fecha <= fecha_post_fin)
  
  impacto_7  <- sum(df2$pred_obs[idx_7]  - df2$pred_cf[idx_7],  na.rm = TRUE)
  impacto_30 <- sum(df2$pred_obs[idx_30] - df2$pred_cf[idx_30], na.rm = TRUE)
  
  impacto_rel_7  <- 100 * impacto_7  / sum(df2$pred_cf[idx_7],  na.rm = TRUE)
  impacto_rel_30 <- 100 * impacto_30 / sum(df2$pred_cf[idx_30], na.rm = TRUE)
  
  # --- Pulse and post coefficients (log scale, robust SE) ---------------------
  coef_interes <- c("pulse", "post")
  
  est <- beta[coef_interes]
  se  <- se_rob[coef_interes]
  
  z  <- est / se
  p  <- 2 * (1 - pnorm(abs(z)))
  ic_low  <- est - 1.96 * se
  ic_high <- est + 1.96 * se
  
  sig <- ifelse(p < 0.001, "***",
                ifelse(p < 0.01, "**",
                       ifelse(p < 0.05, "*",
                              ifelse(p < 0.1, ".", " "))))
  
  tabla_coef <- data.frame(
    parameter  = coef_interes,
    estimate   = as.numeric(est),
    se         = as.numeric(se),
    z          = as.numeric(z),
    p          = as.numeric(p),
    ci_low     = as.numeric(ic_low),
    ci_high    = as.numeric(ic_high),
    sig        = sig,
    stringsAsFactors = FALSE
  )
  
  # --- 95% CI of the cumulative impact (parametric simulation) ----------------
  set.seed(123)
  nsim <- 2000
  beta_sim <- MASS::mvrnorm(nsim, mu = beta, Sigma = vc)
  
  impactos_sim_7  <- numeric(nsim)
  impactos_sim_30 <- numeric(nsim)
  
  for (i in seq_len(nsim)) {
    b <- beta_sim[i, ]
    
    pred_obs_s <- exp(X %*% b)
    pred_cf_s  <- exp(X_cf %*% b)
    pred_cf_s[df2$fecha < fecha_evento] <- NA_real_
    
    impactos_sim_7[i]  <- sum(pred_obs_s[idx_7]  -
                                pred_cf_s[idx_7],  na.rm = TRUE)
    
    impactos_sim_30[i] <- sum(pred_obs_s[idx_30] -
                                pred_cf_s[idx_30], na.rm = TRUE)
  }
  
  ic_7  <- quantile(impactos_sim_7,  c(0.025, 0.975))
  ic_30 <- quantile(impactos_sim_30, c(0.025, 0.975))
  
  # --- Impact table -----------------------------------------------------------
  tabla_impacto <- data.frame(
    window_days = c(7, 31),
    
    impact_abs = c(
      impacto_7,
      impacto_30
    ),
    
    ci_low = c(
      as.numeric(ic_7[1]),
      as.numeric(ic_30[1])
    ),
    
    ci_high = c(
      as.numeric(ic_7[2]),
      as.numeric(ic_30[2])
    ),
    
    impact_rel_pct = c(
      impacto_rel_7,
      impacto_rel_30
    ),
    
    stringsAsFactors = FALSE
  )
  
  # --- Output -----------------------------------------------------------------
  return(list(
    data = df2,
    modelo = mod,
    tabla_coef = tabla_coef,
    impacto = tabla_impacto
  ))
}
