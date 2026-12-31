# ==============================================================================
# R/econometria_hac.R — Estimacion OLS, inferencia Newey-West HAC y diagnostico
# ==============================================================================

#' Estimar las cinco especificaciones principales del estudio
#'
#' @param df_niveles data.frame en niveles (n = 88).
#' @param df_diff data.frame en primeras diferencias (n = 87).
#' @return Lista nombrada de objetos lm.
estimar_modelos_principales <- function(df_niveles, df_diff) {
  list(
    lin_log_a = stats::lm(
      tibc ~ tasa_interbancaria_lag2 + ln_trm + ipc_anual + tasa_90d_lag1 + desempleo,
      data = df_niveles
    ),
    lin_log_b = stats::lm(
      tibc ~ tasa_interbancaria_lag2 + ln_trm + ipc_anual + desempleo,
      data = df_niveles
    ),
    d_lag2 = stats::lm(
      d_tibc ~ d_tasa_interbancaria_lag2 + d_ln_trm + d_ipc_anual + d_desempleo,
      data = df_diff
    ),
    d_lag1 = stats::lm(
      d_tibc ~ d_tasa_interbancaria_lag1 + d_ln_trm + d_ipc_anual + d_desempleo,
      data = df_diff
    ),
    d_lag1_origen = stats::lm(
      d_tibc ~ 0 + d_tasa_interbancaria_lag1 + d_ln_trm + d_ipc_anual + d_desempleo,
      data = df_diff
    )
  )
}

#' Calcular inferencia robusta Newey-West HAC y contraste de traspaso monetario
#'
#' @param modelo Objeto lm estimado.
#' @param lag Rezago de truncamiento Newey-West (por defecto 2).
#' @return Lista con matriz vcov_hac, coeftest, ic95 y contraste_traspaso.
resumen_hac <- function(modelo, lag = 2L) {
  if (!inherits(modelo, "lm")) {
    stop("El argumento 'modelo' debe ser un objeto lm.")
  }

  vcov_hac <- sandwich::NeweyWest(modelo, lag = lag, prewhite = FALSE)
  tabla <- lmtest::coeftest(modelo, vcov. = vcov_hac)

  coefs <- stats::coef(modelo)
  se_vec <- sqrt(diag(vcov_hac))
  df_res <- stats::df.residual(modelo)
  t_crit <- stats::qt(0.975, df = df_res)

  ic95 <- cbind(
    ic_inf = coefs - t_crit * se_vec,
    ic_sup = coefs + t_crit * se_vec
  )

  candidatos <- c(
    "d_tasa_interbancaria_lag1",
    "d_tasa_interbancaria_lag2",
    "tasa_interbancaria_lag2",
    "tasa_interbancaria_lag1"
  )
  var_traspaso <- intersect(candidatos, names(coefs))

  contraste <- NULL
  if (length(var_traspaso) >= 1L) {
    v <- var_traspaso[1L]
    b1 <- unname(coefs[v])
    se1 <- unname(se_vec[v])
    t_gt0 <- b1 / se1
    p_gt0 <- stats::pt(t_gt0, df = df_res, lower.tail = FALSE)
    t_eq1 <- (b1 - 1) / se1
    p_eq1 <- 2 * stats::pt(abs(t_eq1), df = df_res, lower.tail = FALSE)

    contraste <- list(
      variable = v,
      estimacion = b1,
      se_hac = se1,
      df_residual = df_res,
      ic95_inf = unname(ic95[v, "ic_inf"]),
      ic95_sup = unname(ic95[v, "ic_sup"]),
      t_gt0 = t_gt0,
      p_unilateral_gt0 = p_gt0,
      t_eq1 = t_eq1,
      p_bilateral_eq1 = p_eq1
    )
  }

  list(
    vcov_hac = vcov_hac,
    coeftest = tabla,
    ic95 = ic95,
    contraste_traspaso = contraste
  )
}

#' Calcular metricas compactas de ajuste y diagnostico de supuestos
#'
#' @param modelo Objeto lm estimado.
#' @return data.frame de una fila con metricas clave de ajuste y diagnostico.
diagnostico_modelo <- function(modelo) {
  if (!inherits(modelo, "lm")) {
    stop("El argumento 'modelo' debe ser un objeto lm.")
  }

  s <- summary(modelo)
  coefs <- stats::coef(modelo)
  tiene_intercepto <- "(Intercept)" %in% names(coefs)
  max_vif <- if (tiene_intercepto && length(coefs) > 2L) {
    max(car::vif(modelo))
  } else {
    NA_real_
  }

  bp <- lmtest::bptest(modelo)
  dw <- lmtest::dwtest(modelo)
  bg2 <- lmtest::bgtest(modelo, order = 2L)

  data.frame(
    n = as.integer(stats::nobs(modelo)),
    r2 = unname(s$r.squared),
    r2_adj = unname(s$adj.r.squared),
    aic = unname(stats::AIC(modelo)),
    bic = unname(stats::BIC(modelo)),
    max_vif = unname(max_vif),
    bp_p = unname(bp$p.value),
    dw = unname(dw$statistic),
    bg2_p = unname(bg2$p.value)
  )
}
