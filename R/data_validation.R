# ==============================================================================
# R/data_validation.R — Carga y validacion fail-closed de base_final.csv
# ==============================================================================

#' Validar contrato estructural y economico de base_final.csv
#'
#' @param df data.frame con la base mensual procesada.
#' @return El data.frame validado y ordenado por fecha.
validar_base_final <- function(df) {
  if (!is.data.frame(df)) {
    stop("base_final debe ser un data.frame.")
  }

  cols_req <- c(
    "fecha", "t", "tibc",
    "tasa_interbancaria", "tasa_interbancaria_lag1", "tasa_interbancaria_lag2",
    "trm", "ipc_anual", "tasa_90d", "tasa_90d_lag1", "desempleo", "tes10y",
    "ln_tibc", "ln_trm", "ln_tasa_interbancaria_lag2",
    "ln_ipc_anual", "ln_tasa_90d_lag1", "ln_desempleo"
  )

  faltantes <- setdiff(cols_req, names(df))
  if (length(faltantes) > 0L) {
    stop("Columnas requeridas faltantes: ", paste(faltantes, collapse = ", "))
  }

  if (nrow(df) != 88L) {
    stop("Se esperaban exactamente 88 observaciones mensuales; recibidas: ", nrow(df))
  }

  if (anyNA(df[, cols_req, drop = FALSE])) {
    stop("La base contiene valores faltantes (NA); validacion fail-closed activada.")
  }

  df$fecha <- as.Date(df$fecha)
  if (anyNA(df$fecha)) {
    stop("La columna 'fecha' contiene fechas invalidas.")
  }

  df <- df[order(df$fecha), , drop = FALSE]
  rownames(df) <- NULL

  fechas_esperadas <- seq(as.Date("2018-01-01"), as.Date("2025-04-01"), by = "month")
  if (!identical(df$fecha, fechas_esperadas)) {
    stop("Ventana temporal invalida: se esperaba secuencia mensual 2018-01-01 a 2025-04-01.")
  }

  vars_pos <- c(
    "tibc", "trm", "tasa_interbancaria", "tasa_interbancaria_lag1",
    "tasa_interbancaria_lag2", "ipc_anual", "tasa_90d", "tasa_90d_lag1",
    "desempleo", "tes10y"
  )
  for (v in vars_pos) {
    if (!is.numeric(df[[v]]) || !all(is.finite(df[[v]])) || !all(df[[v]] > 0)) {
      stop("Rango economico invalido (se requiere numerico finito > 0) en: ", v)
    }
  }

  if (any(df$tibc >= 100) || any(df$desempleo >= 50) || any(df$trm < 500 | df$trm > 15000)) {
    stop("Valores fuera de rango economico plausible en tibc, desempleo o trm.")
  }

  df
}

#' Cargar base_final.csv con rutas portables y validacion fail-closed
#'
#' @param path Ruta al archivo CSV (por defecto via here::here()).
#' @return data.frame validado con 88 observaciones mensuales.
cargar_base_final <- function(path = here::here("data", "processed", "base_final.csv")) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    stop("Archivo base_final.csv no encontrado en: ", paste(path, collapse = ""))
  }

  df <- readr::read_csv(path, show_col_types = FALSE)
  validar_base_final(df)
}

#' Construir primeras diferencias mensuales (n = 87, 0 NAs)
#'
#' @param df data.frame validado en niveles (88 meses).
#' @return data.frame con primeras diferencias exactas y 87 filas completas.
construir_diferencias <- function(df) {
  df <- validar_base_final(df)

  df_diff <- df[-1L, , drop = FALSE]
  rownames(df_diff) <- NULL

  df_diff$d_tibc <- diff(df$tibc)
  df_diff$d_tasa_interbancaria_lag1 <- diff(df$tasa_interbancaria_lag1)
  df_diff$d_tasa_interbancaria_lag2 <- diff(df$tasa_interbancaria_lag2)
  df_diff$d_ln_trm <- diff(df$ln_trm)
  df_diff$d_ipc_anual <- diff(df$ipc_anual)
  df_diff$d_tasa_90d_lag1 <- diff(df$tasa_90d_lag1)
  df_diff$d_desempleo <- diff(df$desempleo)

  cols_diff <- c(
    "d_tibc", "d_tasa_interbancaria_lag1", "d_tasa_interbancaria_lag2",
    "d_ln_trm", "d_ipc_anual", "d_tasa_90d_lag1", "d_desempleo"
  )
  if (nrow(df_diff) != 87L || anyNA(df_diff[, cols_diff, drop = FALSE])) {
    stop("Error al construir primeras diferencias: se esperaban 87 filas sin NAs.")
  }

  df_diff
}
