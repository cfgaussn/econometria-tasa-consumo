test_that("especificaciones en niveles evidencian colinealidad severa y regresion espuria", {
  df <- cargar_base_final()
  df_diff <- construir_diferencias(df)
  modelos <- estimar_modelos_principales(df, df_diff)

  diag_a <- diagnostico_modelo(modelos$lin_log_a)
  diag_b <- diagnostico_modelo(modelos$lin_log_b)

  expect_gt(diag_a$max_vif, 35)
  expect_equal(diag_a$max_vif, 39.613, tolerance = 1e-2)
  expect_lt(diag_b$max_vif, 4)
  expect_equal(diag_b$max_vif, 3.529, tolerance = 1e-2)

  expect_lt(diag_b$bp_p, 0.001)
  expect_lt(diag_b$dw, 0.50)

  adf_res <- suppressWarnings(tseries::adf.test(stats::residuals(modelos$lin_log_b)))
  expect_gt(adf_res$p.value, 0.10)
  expect_equal(unname(adf_res$p.value), 0.2366, tolerance = 1e-3)
})

test_that("modelo principal D-Lag1 reproduce ajuste, diagnosticos e inferencia HAC", {
  df <- cargar_base_final()
  df_diff <- construir_diferencias(df)
  modelos <- estimar_modelos_principales(df, df_diff)

  diag_d1 <- diagnostico_modelo(modelos$d_lag1)
  hac_d1 <- resumen_hac(modelos$d_lag1, lag = 2L)
  ct <- hac_d1$coeftest

  expect_equal(diag_d1$n, 87L)
  expect_equal(diag_d1$r2, 0.5025, tolerance = 1e-3)
  expect_equal(diag_d1$aic, 115.10, tolerance = 1e-2)
  expect_equal(diag_d1$bic, 129.89, tolerance = 1e-2)
  expect_equal(diag_d1$max_vif, 1.21, tolerance = 2e-2)
  expect_gt(diag_d1$bp_p, 0.50)
  expect_equal(diag_d1$bp_p, 0.8133, tolerance = 1e-3)

  expect_equal(unname(ct["d_tasa_interbancaria_lag1", "Estimate"]), 0.6019, tolerance = 1e-3)
  expect_equal(unname(ct["d_tasa_interbancaria_lag1", "Std. Error"]), 0.0852, tolerance = 1e-3)
  expect_lt(unname(ct["d_tasa_interbancaria_lag1", "Pr(>|t|)"]), 1e-8)

  expect_equal(unname(ct["d_ipc_anual", "Estimate"]), 0.5150, tolerance = 1e-3)
  expect_lt(unname(ct["d_ipc_anual", "Pr(>|t|)"]), 0.01)

  expect_gt(unname(ct["d_ln_trm", "Pr(>|t|)"]), 0.10)
  expect_gt(unname(ct["d_desempleo", "Pr(>|t|)"]), 0.10)
})

test_that("contraste HAC en D-Lag1 confirma traspaso positivo e incompleto", {
  df <- cargar_base_final()
  df_diff <- construir_diferencias(df)
  modelos <- estimar_modelos_principales(df, df_diff)

  traspaso <- resumen_hac(modelos$d_lag1, lag = 2L)$contraste_traspaso

  expect_equal(traspaso$variable, "d_tasa_interbancaria_lag1")
  expect_lt(traspaso$p_unilateral_gt0, 1e-8)
  expect_lt(traspaso$p_bilateral_eq1, 1e-4)
  expect_gt(traspaso$ic95_inf, 0.40)
  expect_lt(traspaso$ic95_sup, 0.80)
})

test_that("D-Lag1 Origen es consistente y mejora BIC respecto a D-Lag1", {
  df <- cargar_base_final()
  df_diff <- construir_diferencias(df)
  modelos <- estimar_modelos_principales(df, df_diff)

  diag_d1 <- diagnostico_modelo(modelos$d_lag1)
  diag_orig <- diagnostico_modelo(modelos$d_lag1_origen)
  ct_orig <- resumen_hac(modelos$d_lag1_origen, lag = 2L)$coeftest

  expect_true(is.na(diag_orig$max_vif))
  expect_equal(unname(ct_orig["d_tasa_interbancaria_lag1", "Estimate"]), 0.5799, tolerance = 1e-3)
  expect_equal(unname(ct_orig["d_tasa_interbancaria_lag1", "Std. Error"]), 0.0905, tolerance = 1e-3)
  expect_lt(unname(ct_orig["d_tasa_interbancaria_lag1", "Pr(>|t|)"]), 1e-7)
  expect_equal(diag_orig$bic, 129.04, tolerance = 1e-2)
  expect_lt(diag_orig$bic, diag_d1$bic)
})
