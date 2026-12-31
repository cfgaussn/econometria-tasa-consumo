test_that("base_final.csv cumple contrato estructural, temporal y de completitud", {
  df <- cargar_base_final()

  expect_s3_class(df, "data.frame")
  expect_equal(nrow(df), 88L)
  expect_equal(min(df$fecha), as.Date("2018-01-01"))
  expect_equal(max(df$fecha), as.Date("2025-04-01"))
  expect_equal(sum(is.na(df)), 0L)

  cols_clave <- c(
    "fecha", "tibc", "tasa_interbancaria", "tasa_interbancaria_lag1",
    "tasa_interbancaria_lag2", "ln_trm", "ipc_anual", "tasa_90d_lag1", "desempleo"
  )
  expect_true(all(cols_clave %in% names(df)))
})

test_that("construir_diferencias genera 87 filas sin NAs y coincide con diff()", {
  df <- cargar_base_final()
  df_diff <- construir_diferencias(df)

  expect_equal(nrow(df_diff), 87L)
  expect_equal(sum(is.na(df_diff)), 0L)
  expect_equal(df_diff$d_tibc, diff(df$tibc), tolerance = 1e-12)
  expect_equal(
    df_diff$d_tasa_interbancaria_lag1,
    diff(df$tasa_interbancaria_lag1),
    tolerance = 1e-12
  )
  expect_equal(
    df_diff$d_tasa_interbancaria_lag2,
    diff(df$tasa_interbancaria_lag2),
    tolerance = 1e-12
  )
  expect_equal(df_diff$d_ipc_anual, diff(df$ipc_anual), tolerance = 1e-12)
  expect_equal(df_diff$d_ln_trm, diff(df$ln_trm), tolerance = 1e-12)
  expect_equal(df_diff$d_desempleo, diff(df$desempleo), tolerance = 1e-12)
})

test_that("validacion fail-closed rechaza NA inyectado, columna faltante y archivo inexistente", {
  df_ok <- cargar_base_final()

  df_na <- df_ok
  df_na$tibc[10L] <- NA_real_
  expect_error(validar_base_final(df_na), "NA")

  df_sin_col <- df_ok[, setdiff(names(df_ok), "ipc_anual"), drop = FALSE]
  expect_error(validar_base_final(df_sin_col), "faltantes")

  tmp_csv <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp_csv), add = TRUE)
  readr::write_csv(df_na, tmp_csv)
  expect_error(cargar_base_final(tmp_csv), "NA")

  expect_error(cargar_base_final(tempfile(fileext = ".csv")), "no encontrado")
})
