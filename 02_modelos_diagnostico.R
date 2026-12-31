# ==============================================================================
# 02_modelos_diagnostico.R — Diagnóstico econométrico sobre datos reales
# Proyecto: Econometría — Determinantes de la Tasa Activa de Consumo (Colombia)
# Insumo único: data/processed/base_final.csv (88 meses: 2018-01 a 2025-04)
# ==============================================================================

suppressPackageStartupMessages({
  library(here)
  library(readr)
  library(dplyr)
  library(car)
  library(lmtest)
  library(sandwich)
  library(tseries)
})

options(width = 120)

source(here::here("R", "data_validation.R"))
source(here::here("R", "econometria_hac.R"))

# Lectura, validación fail-closed y estimación modular de modelos principales
df <- cargar_base_final()
df_diff <- construir_diferencias(df)
modelos <- estimar_modelos_principales(df, df_diff)

cat("================================================================================\n")
cat("BLOQUE A: DESCRIPTIVOS Y CORRELACION\n")
cat("================================================================================\n")

vars_desc <- c("tibc", "tasa_interbancaria_lag2", "trm", "ln_trm", "ipc_anual", "tasa_90d_lag1", "desempleo")
print(summary(df[, vars_desc]))

cat("\nDesviacion estandar:\n")
print(round(sapply(df[, vars_desc], sd), 4))

vars_exp <- c("tasa_interbancaria_lag2", "ln_trm", "ipc_anual", "tasa_90d_lag1", "desempleo")
cat("\nMatriz de correlaciones entre explicativas:\n")
print(round(cor(df[, vars_exp]), 4))

cat("\nCorrelacion de cada explicativa con tibc:\n")
print(round(cor(df[, vars_exp], df$tibc), 4))

cat("\n================================================================================\n")
cat("BLOQUE B: ESPECIFICACION Y COLINEALIDAD (A vs. B)\n")
cat("================================================================================\n")

mod_A <- modelos$lin_log_a
mod_B <- modelos$lin_log_b

cat("\n--- Especificacion A (con tasa_90d_lag1) ---\n")
cat("R2 =", round(summary(mod_A)$r.squared, 4),
    "| R2_adj =", round(summary(mod_A)$adj.r.squared, 4),
    "| AIC =", round(AIC(mod_A), 2),
    "| BIC =", round(BIC(mod_A), 2), "\n")
cat("VIF(A):\n")
print(round(vif(mod_A), 3))

cat("\n--- Especificacion B (sin tasa_90d_lag1) ---\n")
cat("R2 =", round(summary(mod_B)$r.squared, 4),
    "| R2_adj =", round(summary(mod_B)$adj.r.squared, 4),
    "| AIC =", round(AIC(mod_B), 2),
    "| BIC =", round(BIC(mod_B), 2), "\n")
cat("VIF(B):\n")
print(round(vif(mod_B), 3))

step_A <- step(mod_A, direction = "both", trace = 0)
step_B <- step(mod_B, direction = "both", trace = 0)
cat("\nstep(A, both):", deparse(formula(step_A)), "| AIC =", round(AIC(step_A), 2), "\n")
cat("step(B, both):", deparse(formula(step_B)), "| AIC =", round(AIC(step_B), 2), "\n")

cat("\n================================================================================\n")
cat("BLOQUE C: COMPARACION DE FORMAS FUNCIONALES\n")
cat("================================================================================\n")

# Sobre Especificación B (menor colinealidad)
mod_B_lin    <- lm(tibc ~ tasa_interbancaria_lag2 + trm + ipc_anual + desempleo, data = df)
mod_B_linlog <- mod_B
mod_B_loglog <- lm(ln_tibc ~ ln_tasa_interbancaria_lag2 + ln_trm + ln_ipc_anual + ln_desempleo, data = df)

# Sobre Especificación A (para referencia comparativa)
mod_A_lin    <- lm(tibc ~ tasa_interbancaria_lag2 + trm + ipc_anual + tasa_90d_lag1 + desempleo, data = df)
mod_A_linlog <- mod_A
mod_A_loglog <- lm(ln_tibc ~ ln_tasa_interbancaria_lag2 + ln_trm + ln_ipc_anual + ln_tasa_90d_lag1 + ln_desempleo, data = df)

resumen_modelo <- function(m, nombre) {
  s <- summary(m)
  data.frame(
    modelo = nombre,
    R2 = round(s$r.squared, 4),
    R2_adj = round(s$adj.r.squared, 4),
    sigma = round(s$sigma, 4),
    AIC = round(AIC(m), 2),
    BIC = round(BIC(m), 2),
    max_VIF = round(max(vif(m)), 2)
  )
}

comp_ff <- bind_rows(
  resumen_modelo(mod_B_lin,    "B_Lineal (trm)"),
  resumen_modelo(mod_B_linlog, "B_Lin-Log (ln_trm)"),
  resumen_modelo(mod_B_loglog, "B_Log-Log"),
  resumen_modelo(mod_A_lin,    "A_Lineal (trm)"),
  resumen_modelo(mod_A_linlog, "A_Lin-Log (ln_trm)"),
  resumen_modelo(mod_A_loglog, "A_Log-Log")
)
print(comp_ff, row.names = FALSE)

cat("\n--- Coeficientes B_Log-Log ---\n")
print(summary(mod_B_loglog)$coefficients)

cat("\n--- Modelos auxiliares Log-Lin de tendencia temporal ---\n")
mod_tend_tibc <- lm(ln_tibc ~ t, data = df)
mod_tend_trm  <- lm(ln_trm  ~ t, data = df)

b_tibc <- coef(mod_tend_tibc)["t"]
b_trm  <- coef(mod_tend_trm)["t"]

cat(sprintf("ln_tibc ~ t: beta = %.6f (p = %.4g) | tasa instantanea = %.4f%%/mes | tasa compuesta = %.4f%%/mes | anualizada = %.2f%%/anio | R2 = %.4f\n",
            b_tibc, summary(mod_tend_tibc)$coefficients["t", 4],
            100 * b_tibc, 100 * (exp(b_tibc) - 1), 100 * (exp(12 * b_tibc) - 1), summary(mod_tend_tibc)$r.squared))
cat(sprintf("ln_trm  ~ t: beta = %.6f (p = %.4g) | tasa instantanea = %.4f%%/mes | tasa compuesta = %.4f%%/mes | anualizada = %.2f%%/anio | R2 = %.4f\n",
            b_trm, summary(mod_tend_trm)$coefficients["t", 4],
            100 * b_trm, 100 * (exp(b_trm) - 1), 100 * (exp(12 * b_trm) - 1), summary(mod_tend_trm)$r.squared))

cat("\n--- ANOVA de mod_B (Lin-Log) ---\n")
print(anova(mod_B))

cat("\n================================================================================\n")
cat("BLOQUE D: VALIDACION DE SUPUESTOS E INFERENCIA (MCO vs HC3 vs HAC)\n")
cat("================================================================================\n")

diagnosticar_modelo <- function(m, etiqueta) {
  cat("\n--------------------------------------------------------------------------------\n")
  cat("MODELO:", etiqueta, "\n")
  cat("--------------------------------------------------------------------------------\n")
  res <- residuals(m)
  sh <- shapiro.test(res)
  jb <- jarque.bera.test(res)
  bp <- bptest(m)
  dw <- dwtest(m)
  bg <- bgtest(m, order = 2)

  cat(sprintf("Shapiro-Wilk : W = %.4f, p = %.4g\n", sh$statistic, sh$p.value))
  cat(sprintf("Jarque-Bera  : X2 = %.4f, df = %d, p = %.4g\n", jb$statistic, jb$parameter, jb$p.value))
  cat(sprintf("Breusch-Pagan: BP = %.4f, df = %d, p = %.4g\n", bp$statistic, bp$parameter, bp$p.value))
  cat(sprintf("Durbin-Watson: DW = %.4f, p = %.4g\n", dw$statistic, dw$p.value))
  cat(sprintf("Breusch-Godfrey (orden 2): LM = %.4f, df = %d, p = %.4g\n", bg$statistic, bg$parameter, bg$p.value))

  vc_hc3   <- vcovHC(m, type = "HC3")
  vc_nw2   <- NeweyWest(m, lag = 2, prewhite = FALSE)
  vc_nwaut <- NeweyWest(m, prewhite = FALSE)

  cat("\n[1] MCO clasico:\n")
  print(coeftest(m))
  cat("\n[2] Robusto HC3:\n")
  print(coeftest(m, vcov. = vc_hc3))
  cat("\n[3] Robusto HAC (Newey-West lag = 2, prewhite = FALSE):\n")
  ct_nw2 <- coeftest(m, vcov. = vc_nw2)
  print(ct_nw2)
  cat("\n[4] Robusto HAC (Newey-West lag automatico, prewhite = FALSE):\n")
  ct_nwa <- coeftest(m, vcov. = vc_nwaut)
  print(ct_nwa)

  cat("\nIntervalos de confianza 95% (HAC NW lag = 2):\n")
  print(round(coefci(m, vcov. = vc_nw2), 4))

  # Pruebas de hipotesis formales sobre beta_1 (tasa_interbancaria_lag2) con HAC lag=2 y lag auto
  if ("tasa_interbancaria_lag2" %in% names(coef(m))) {
    df_res <- df.residual(m)
    for (nm_vc in c("HAC_NW_lag2", "HAC_NW_auto")) {
      vc <- if (nm_vc == "HAC_NW_lag2") vc_nw2 else vc_nwaut
      b1 <- coef(m)["tasa_interbancaria_lag2"]
      se1 <- sqrt(vc["tasa_interbancaria_lag2", "tasa_interbancaria_lag2"])
      t_gt0 <- b1 / se1
      p_gt0 <- pt(t_gt0, df = df_res, lower.tail = FALSE)
      t_eq1 <- (b1 - 1) / se1
      p_eq1 <- 2 * pt(abs(t_eq1), df = df_res, lower.tail = FALSE)
      cat(sprintf("\nHipotesis beta_1 [%s] (b1 = %.4f, SE = %.4f, gl = %d):\n", nm_vc, b1, se1, df_res))
      cat(sprintf("  H0: beta_1 <= 0 vs Ha: beta_1 > 0 -> t = %.4f, p_unilateral = %.4g\n", t_gt0, p_gt0))
      cat(sprintf("  H0: beta_1 = 1  vs Ha: beta_1 != 1 -> t = %.4f, p_bilateral  = %.4g\n", t_eq1, p_eq1))
    }
  }
}

diagnosticar_modelo(mod_B, "Especificacion B (Lin-Log, sin tasa_90d_lag1)")
diagnosticar_modelo(mod_A, "Especificacion A (Lin-Log, con tasa_90d_lag1)")

cat("\n================================================================================\n")
cat("BLOQUE E: ESTACIONARIEDAD (ADF), COINTEGRACION Y PRIMERAS DIFERENCIAS\n")
cat("================================================================================\n")

series_adf <- list(
  tibc               = df$tibc,
  tasa_interbancaria = df$tasa_interbancaria,
  ln_trm             = df$ln_trm,
  ipc_anual          = df$ipc_anual,
  tasa_90d           = df$tasa_90d,
  desempleo          = df$desempleo,
  resid_mod_B        = residuals(mod_B),
  resid_mod_A        = residuals(mod_A)
)

cat("\n--- Pruebas ADF (niveles y residuos Engle-Granger) ---\n")
adf_res <- lapply(names(series_adf), function(nm) {
  tst <- suppressWarnings(adf.test(series_adf[[nm]]))
  data.frame(
    serie = nm,
    DF_stat = round(unname(tst$statistic), 4),
    lag = unname(tst$parameter),
    p_value = round(tst$p.value, 4)
  )
})
print(bind_rows(adf_res), row.names = FALSE)

cat("\nObservaciones en primeras diferencias:", nrow(df_diff), "\n")

# Modelos en primeras diferencias
mod_D_B      <- modelos$d_lag2
mod_D_B_orig <- lm(d_tibc ~ 0 + d_tasa_interbancaria_lag2 + d_ln_trm + d_ipc_anual + d_desempleo, data = df_diff)
mod_D_A      <- lm(d_tibc ~ d_tasa_interbancaria_lag2 + d_ln_trm + d_ipc_anual + d_tasa_90d_lag1 + d_desempleo, data = df_diff)
mod_D_lag1   <- modelos$d_lag1

cat("\n--- Comparativa modelos en primeras diferencias ---\n")
comp_diff <- bind_rows(
  data.frame(modelo = "D_B (con intercepto, lag2)",  R2 = round(summary(mod_D_B)$r.squared, 4),      R2_adj = round(summary(mod_D_B)$adj.r.squared, 4),      AIC = round(AIC(mod_D_B), 2),      BIC = round(BIC(mod_D_B), 2)),
  data.frame(modelo = "D_B_origen (0 +, lag2)",      R2 = round(summary(mod_D_B_orig)$r.squared, 4), R2_adj = round(summary(mod_D_B_orig)$adj.r.squared, 4), AIC = round(AIC(mod_D_B_orig), 2), BIC = round(BIC(mod_D_B_orig), 2)),
  data.frame(modelo = "D_A (+ d_tasa_90d_lag1)",     R2 = round(summary(mod_D_A)$r.squared, 4),      R2_adj = round(summary(mod_D_A)$adj.r.squared, 4),      AIC = round(AIC(mod_D_A), 2),      BIC = round(BIC(mod_D_A), 2)),
  data.frame(modelo = "D_sensibilidad (lag1)",       R2 = round(summary(mod_D_lag1)$r.squared, 4),   R2_adj = round(summary(mod_D_lag1)$adj.r.squared, 4),   AIC = round(AIC(mod_D_lag1), 2),   BIC = round(BIC(mod_D_lag1), 2))
)
print(comp_diff, row.names = FALSE)

cat("\n--- VIF en primeras diferencias ---\n")
cat("VIF(D_B):\n"); print(round(vif(mod_D_B), 3))
cat("VIF(D_A):\n"); print(round(vif(mod_D_A), 3))

# Diagnóstico de supuestos en primeras diferencias
diag_diff <- function(m, etiqueta) {
  cat("\n--- Supuestos:", etiqueta, "---\n")
  res <- residuals(m)
  sh <- shapiro.test(res)
  bp <- bptest(m)
  dw <- dwtest(m)
  bg <- bgtest(m, order = 2)
  cat(sprintf("Shapiro-Wilk : W = %.4f, p = %.4g\n", sh$statistic, sh$p.value))
  cat(sprintf("Breusch-Pagan: BP = %.4f, df = %d, p = %.4g\n", bp$statistic, bp$parameter, bp$p.value))
  cat(sprintf("Durbin-Watson: DW = %.4f, p = %.4g\n", dw$statistic, dw$p.value))
  cat(sprintf("Breusch-Godfrey (orden 2): LM = %.4f, df = %d, p = %.4g\n", bg$statistic, bg$parameter, bg$p.value))
  cat("MCO clasico:\n")
  print(coeftest(m))
  cat("HAC (Newey-West lag = 2, prewhite = FALSE):\n")
  print(coeftest(m, vcov. = NeweyWest(m, lag = 2, prewhite = FALSE)))
}

diag_diff(mod_D_B,      "D_B (con intercepto, lag2)")
diag_diff(mod_D_B_orig, "D_B_origen (sin intercepto 0+, lag2)")
diag_diff(mod_D_A,      "D_A (con d_tasa_90d_lag1)")
diag_diff(mod_D_lag1,   "D_sensibilidad (con d_tasa_interbancaria_lag1)")
