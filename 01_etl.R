# ==============================================================================
# 01_etl.R — Descarga (opcional) y construcción reproducible de base_final.csv
# Proyecto: Econometría — Determinantes de la Tasa Activa de Consumo (Colombia)
# Ventana final: 2018-01-01 a 2025-04-01 (88 observaciones mensuales, 0 NAs)
# ==============================================================================

suppressPackageStartupMessages({
  library(here)
  library(readr)
  library(dplyr)
  library(lubridate)
})

# Interruptor para re-descargar datos crudos desde APIs públicas (FALSE por defecto)
actualizar_api <- FALSE

dir_raw <- here::here("data", "raw")
dir_proc <- here::here("data", "processed")
dir.create(dir_raw, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_proc, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 1. Descarga opcional vía API (datos.gov.co + FRED con --http1.1)
# ------------------------------------------------------------------------------
descargar_csv <- function(url, destino) {
  cmd <- sprintf(
    'curl --http1.1 -fsSL -A "econometria-tasa-consumo/1.0" -o "%s" "%s"',
    destino, url
  )
  status <- system(cmd)
  if (status != 0) {
    stop("Error al descargar ", url, " (código curl: ", status, ")")
  }
}

if (actualizar_api) {
  message("Actualizando archivos crudos en data/raw/ vía API...")
  descargar_csv(
    "https://www.datos.gov.co/resource/pare-7x5i.csv?$limit=50000",
    file.path(dir_raw, "tibc_sfc.csv")
  )
  descargar_csv(
    "https://www.datos.gov.co/resource/32sa-8pi3.csv?$where=vigenciadesde%3E%3D%272014-01-01T00%3A00%3A00%27%20AND%20vigenciadesde%3C%3D%272025-12-31T23%3A59%3A59%27&$limit=50000&$order=vigenciadesde%20ASC",
    file.path(dir_raw, "trm_sfc.csv")
  )
  descargar_csv(
    "https://fred.stlouisfed.org/graph/fredgraph.csv?id=COLIRSTCI01STM",
    file.path(dir_raw, "fred_tasa_interbancaria.csv")
  )
  descargar_csv(
    "https://fred.stlouisfed.org/graph/fredgraph.csv?id=COLCPALTT01GYM",
    file.path(dir_raw, "fred_ipc_anual.csv")
  )
  descargar_csv(
    "https://fred.stlouisfed.org/graph/fredgraph.csv?id=COLIR3TIB01STM",
    file.path(dir_raw, "fred_tasa_90d.csv")
  )
  descargar_csv(
    "https://fred.stlouisfed.org/graph/fredgraph.csv?id=COLLRHUTTTTSTSAM",
    file.path(dir_raw, "fred_desempleo.csv")
  )
  descargar_csv(
    "https://fred.stlouisfed.org/graph/fredgraph.csv?id=COLIRLTLT01STM",
    file.path(dir_raw, "fred_tes10y.csv")
  )
}

# ------------------------------------------------------------------------------
# 2. Lectura y limpieza de cada fuente en data/raw/
# ------------------------------------------------------------------------------

# 2.1 TIBC (Superintendencia Financiera — modalidad CONSUMO Y ORDINARIO, régimen mensual >= 2018)
tibc_raw <- read_csv(
  file.path(dir_raw, "tibc_sfc.csv"),
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
)

tibc <- tibc_raw %>%
  filter(modalidad == "CONSUMO Y ORDINARIO") %>%
  transmute(
    fecha = as.Date(substr(vigencia_desde, 1, 10)),
    tibc  = parse_number(interes_bancario_corriente)
  ) %>%
  filter(fecha >= as.Date("2018-01-01")) %>%
  arrange(fecha)

# Fail-closed: verificar 1 registro único por mes en el régimen mensual
stopifnot(!anyDuplicated(tibc$fecha))
stopifnot(all(!is.na(tibc$fecha)), all(!is.na(tibc$tibc)))

# 2.2 TRM (Superintendencia Financiera — promedio mensual)
trm_raw <- read_csv(
  file.path(dir_raw, "trm_sfc.csv"),
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
)

trm <- trm_raw %>%
  transmute(
    fecha = floor_date(as.Date(substr(vigenciadesde, 1, 10)), "month"),
    valor = as.numeric(valor)
  ) %>%
  group_by(fecha) %>%
  summarise(trm = mean(valor, na.rm = TRUE), .groups = "drop") %>%
  arrange(fecha)

# 2.3 Series mensuales FRED (helper simple para leer fecha + valor)
leer_fred <- function(archivo, nombre_var) {
  df <- read_csv(file.path(dir_raw, archivo), show_col_types = FALSE)
  stopifnot(ncol(df) == 2, names(df)[1] == "observation_date")
  names(df) <- c("fecha", nombre_var)
  df %>%
    mutate(
      fecha = as.Date(fecha),
      !!nombre_var := as.numeric(.data[[nombre_var]])
    ) %>%
    arrange(fecha)
}

tasa_interbancaria <- leer_fred("fred_tasa_interbancaria.csv", "tasa_interbancaria")
ipc_anual          <- leer_fred("fred_ipc_anual.csv",          "ipc_anual")
tasa_90d           <- leer_fred("fred_tasa_90d.csv",           "tasa_90d")
desempleo          <- leer_fred("fred_desempleo.csv",          "desempleo")
tes10y             <- leer_fred("fred_tes10y.csv",             "tes10y")

# ------------------------------------------------------------------------------
# 3. Unión de explicativas (2014-01 a 2025-04), rezagos y ventana final (2018-01 a 2025-04)
# ------------------------------------------------------------------------------
explicativas <- trm %>%
  inner_join(tasa_interbancaria, by = "fecha") %>%
  inner_join(ipc_anual,          by = "fecha") %>%
  inner_join(tasa_90d,           by = "fecha") %>%
  inner_join(desempleo,          by = "fecha") %>%
  inner_join(tes10y,             by = "fecha") %>%
  filter(fecha >= as.Date("2014-01-01"), fecha <= as.Date("2025-04-01")) %>%
  arrange(fecha) %>%
  mutate(
    # Rezagos calculados ANTES de recortar a 2018-01-01 (sin pérdida de observaciones iniciales)
    tasa_interbancaria_lag1 = dplyr::lag(tasa_interbancaria, 1),
    tasa_interbancaria_lag2 = dplyr::lag(tasa_interbancaria, 2),
    tasa_90d_lag1           = dplyr::lag(tasa_90d, 1)
  )

# Unir con TIBC y filtrar ventana limpia mensual
base_final <- explicativas %>%
  inner_join(tibc, by = "fecha") %>%
  filter(fecha >= as.Date("2018-01-01"), fecha <= as.Date("2025-04-01")) %>%
  arrange(fecha)

# Verificar positividad estricta antes de aplicar logaritmos
vars_log <- c("tibc", "trm", "tasa_interbancaria_lag2", "ipc_anual", "tasa_90d_lag1", "desempleo")
for (v in vars_log) {
  if (!all(base_final[[v]] > 0, na.rm = TRUE)) {
    stop("Positividad estricta violada para log() en variable: ", v)
  }
}

base_final <- base_final %>%
  mutate(
    t                          = row_number(),
    ln_tibc                    = log(tibc),
    ln_trm                     = log(trm),
    ln_tasa_interbancaria_lag2 = log(tasa_interbancaria_lag2),
    ln_ipc_anual               = log(ipc_anual),
    ln_tasa_90d_lag1           = log(tasa_90d_lag1),
    ln_desempleo               = log(desempleo)
  ) %>%
  select(
    fecha, t, tibc,
    tasa_interbancaria, tasa_interbancaria_lag1, tasa_interbancaria_lag2,
    trm, ipc_anual, tasa_90d, tasa_90d_lag1, desempleo, tes10y,
    ln_tibc, ln_trm, ln_tasa_interbancaria_lag2, ln_ipc_anual, ln_tasa_90d_lag1, ln_desempleo
  )

# ------------------------------------------------------------------------------
# 4. Validaciones fail-closed y exportación
# ------------------------------------------------------------------------------
fechas_esperadas <- seq(as.Date("2018-01-01"), as.Date("2025-04-01"), by = "month")

stopifnot(
  nrow(base_final) == 88L,
  all(!is.na(base_final)),
  identical(base_final$fecha, fechas_esperadas)
)

ruta_salida <- file.path(dir_proc, "base_final.csv")
write_csv(base_final, ruta_salida)

cat("ETL COMPLETADO OK:", ruta_salida, "\n")
cat("Dimensiones:", nrow(base_final), "filas x", ncol(base_final), "columnas\n")
cat("Rango de fechas:", as.character(min(base_final$fecha)), "a", as.character(max(base_final$fecha)), "\n")
cat("Total NAs:", sum(is.na(base_final)), "\n\n")
cat("--- Primeras 3 filas ---\n")
print(as.data.frame(head(base_final, 3)), row.names = FALSE)
cat("\n--- Ultimas 3 filas ---\n")
print(as.data.frame(tail(base_final, 3)), row.names = FALSE)
