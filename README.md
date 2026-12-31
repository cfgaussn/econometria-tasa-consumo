# Transmisión de la Política Monetaria y *Pricing* de Crédito de Consumo en Colombia (2018–2025)

[![CI](https://github.com/cfgaussn/econometria-tasa-consumo/actions/workflows/ci.yml/badge.svg)](https://github.com/cfgaussn/econometria-tasa-consumo/actions/workflows/ci.yml)
[![Reporte Interactivo — GitHub Pages](https://img.shields.io/badge/Live%20Report-GitHub%20Pages-1B4F72?logo=githubpages&logoColor=white)](https://cfgaussn.github.io/econometria-tasa-consumo/)
[![Licencia: MIT](https://img.shields.io/badge/Licencia-MIT-green.svg)](LICENSE)

Estudio econométrico aplicado y reproducible en **R** sobre la transmisión de la tasa de política monetaria (vía tasa interbancaria) y los determinantes macrofinancieros de la **Tasa de Interés Bancario Corriente (TIBC)** de crédito de consumo y ordinario en Colombia (`2018-01` a `2025-04`, `n = 88`).

> **Informe interactivo en línea:** [https://cfgaussn.github.io/econometria-tasa-consumo/](https://cfgaussn.github.io/econometria-tasa-consumo/)

---

## Resumen ejecutivo para negocio (tesorería, riesgo y *pricing*)

- **Traspaso positivo pero incompleto a 1 mes:** En la especificación principal en primeras diferencias (**`D-Lag1`**, `n = 87`), un incremento de `+1.00 p.p.` en la tasa interbancaria rezagada 1 mes se asocia con **`+0.6019 p.p.`** en la TIBC (`SE HAC = 0.0852`, IC 95 % `[0.4323, 0.7715]`, `p = 4.88e-10`, `R² = 0.5025`), y **`+0.5799 p.p.`** (`BIC = 129.04`) en la especificación parsimoniosa sin intercepto (**`D-Lag1 Origen`**). Se rechaza el traspaso completo (`H0: δ₁ = 1`).
- **Inflación de corto plazo significativa; TRM y desempleo no significativos:** `d_ipc_anual` es estadísticamente significativo en ambos modelos (`+0.5150 p.p.`, `p = 0.0029` en `D-Lag1`; `+0.5224 p.p.`, `p = 0.0063` en `D-Lag1 Origen`), mientras que `d_ln_trm` (`p = 0.5122`) y `d_desempleo` (`p = 0.5281`) no resultan significativos en el horizonte mensual.
- **Rigor metodológico (*fail-closed*):** Se detecta regresión espuria en niveles (`ADF residuos p = 0.2366`, `DW = 0.3045`, `BP p = 4.90e-05`), se corrige la multicolinealidad severa (`VIF: 39.61 → 1.21`) al excluir `tasa_90d_lag1` y pasar a primeras diferencias, y toda la inferencia se reporta con errores estándar robustos **Newey-West HAC (`lag = 2`)**.

## Comparativa de modelos

Estimaciones conciliadas con la salida en vivo de `02_modelos_diagnostico.R` (errores estándar HAC Newey-West, `lag = 2`, `prewhite = FALSE`):

| Modelo | Muestra (`n`) | `R²` | `AIC` | `BIC` | Máx. `VIF` | Coeficiente principal (`SE HAC`) | `p`-valor |
| :--- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `Lin-Log A` (niveles + `tasa_90d_lag1`) | 88 | 0.8554 | 329.08 | 346.42 | 39.61 | `β₁ = -0.3099 (0.3469)` | 0.3742 |
| `Lin-Log B` (niveles sin `tasa_90d_lag1`) | 88 | 0.8309 | 340.82 | 355.69 | 3.53 | `β₁ = 0.3931 (0.1228)` | 0.0019 |
| `D-Lag2` (primeras diferencias, rezago 2) | 87 | 0.2999 | 144.83 | 159.62 | 1.22 | `δ₁ = 0.1330 (0.1767)` | 0.4537 |
| **`D-Lag1` (principal, rezago 1)** | **87** | **0.5025** | **115.10** | **129.89** | **1.21** | **`δ₁ = 0.6019 (0.0852)`** | **`4.88e-10`** |
| `D-Lag1 Origen` (sin intercepto) | 87 | 0.4837 | 116.71 | 129.04 | — | `δ₁ = 0.5799 (0.0905)` | `8.52e-09` |

## Visualizaciones clave

### Evolución mensual en niveles (2018–2025)
![Evolución mensual de tasas e inflación en Colombia (2018–2025)](docs/figures/01_series_niveles.png)

### Traspaso de corto plazo (`D-Lag1`)
![Traspaso de corto plazo: Δ TIBC vs. Δ Tasa Interbancaria (t−1)](docs/figures/02_traspaso_dlag1.png)

## Arquitectura y stack técnico

- **ETL 100 % vía API (`01_etl.R`):** descarga reproducible desde APIs públicas sin insumos manuales, con limpieza y validaciones *fail-closed*:
  - **Superintendencia Financiera de Colombia (`datos.gov.co`):** `pare-7x5i` (TIBC consumo y ordinario) y `32sa-8pi3` (TRM).
  - **FRED / OCDE (CSV directo sin API key):** `COLIRSTCI01STM` (tasa interbancaria), `COLCPALTT01GYM` (IPC anual %), `COLIR3TIB01STM` (tasa 90 días), `COLLRHUTTTTSTSAM` (desempleo mensual) y `COLIRLTLT01STM` (TES 10 años).
- **Modelado y diagnóstico en R (`02_modelos_diagnostico.R`):** `lmtest`, `sandwich`, `tseries`, `car`, `stargazer`, `ggplot2`.
- **Reporte reproducible (`informe_final.Rmd`):** salida dual R Markdown — HTML interactivo (publicado en `docs/index.html` vía GitHub Pages) y PDF tipografiado en LaTeX (`pdflatex`, `fvextra`, `xurl`, `0 Overfull \hbox`).

## Estructura del repositorio

```text
econometria-tasa-consumo/
├── .github/
│   └── workflows/
│       └── ci.yml                   # GitHub Actions CI (lintr, testthat, diagnóstico y render HTML)
├── R/
│   ├── data_validation.R            # Carga portable (here) y validaciones fail-closed
│   └── econometria_hac.R            # Estimación OLS, inferencia Newey-West HAC y diagnóstico
├── tests/
│   └── testthat/
│       ├── helper-load.R            # Carga de dependencias y módulos R/
│       ├── test-data-integrity.R    # Contratos estructurales, diferencias y pruebas negativas
│       └── test-econometria-hac.R   # Regresión espuria, VIF, D-Lag1, HAC y D-Lag1 Origen
├── data/
│   └── processed/
│       └── base_final.csv           # Base mensual limpia (2018-01 a 2025-04, n = 88, 0 NAs)
├── docs/
│   ├── .nojekyll                    # Publicación estática directa en GitHub Pages
│   ├── index.html                   # Informe interactivo compilado
│   └── figures/
│       ├── 01_series_niveles.png    # Series en niveles (300 dpi)
│       └── 02_traspaso_dlag1.png    # Dispersión y recta OLS D-Lag1 (300 dpi)
├── 01_etl.R                         # ETL 100 % API + validaciones fail-closed
├── 02_modelos_diagnostico.R         # Diagnóstico econométrico completo en consola
├── informe_final.Rmd                # Informe reproducible (HTML + PDF, 12 referencias APA 7)
├── econometria-tasa-consumo.Rproj   # Proyecto RStudio (UTF-8)
├── .lintr                           # Configuración de análisis estático (lintr)
├── .renvignore                      # Exclusiones para snapshot reproducible
├── renv.lock                        # Lockfile CRAN de dependencias R
├── .gitignore
├── LICENSE                          # Licencia MIT
└── README.md
```

## Calidad, pruebas y reproducibilidad

Las dependencias del proyecto están fijadas en `renv.lock` (CRAN) y se verifican automáticamente en cada `push` y `pull_request` a `main` mediante `.github/workflows/ci.yml` (100 % offline sobre `data/processed/base_final.csv`):

```bash
# Restaurar el entorno reproducible desde renv.lock
Rscript -e "renv::restore(prompt = FALSE)"

# Ejecutar suite de pruebas unitarias y econométricas (testthat)
Rscript -e "testthat::test_dir('tests/testthat', stop_on_failure = TRUE)"

# Ejecutar análisis estático (lintr) sobre módulos R/ y pruebas
Rscript -e "lints <- c(lintr::lint_dir('R'), lintr::lint_dir('tests/testthat')); print(lints); if (length(lints) > 0) quit(status = 1)"
```

## Reproducción portable

Desde la raíz del repositorio (con R y los paquetes `readr`, `dplyr`, `tidyr`, `lubridate`, `ggplot2`, `GGally`, `corrplot`, `car`, `lmtest`, `sandwich`, `tseries`, `stargazer`, `knitr` y `rmarkdown` instalados):

```bash
# 1. (Opcional) Refrescar/reconstruir data/processed/base_final.csv
Rscript 01_etl.R

# 2. Ejecutar el diagnóstico econométrico completo en consola
Rscript 02_modelos_diagnostico.R

# 3. Compilar el informe final en HTML y PDF
Rscript -e "rmarkdown::render('informe_final.Rmd', output_format = 'all')"
```

## Origen y licencia

Proyecto desarrollado originalmente en el marco de la **Maestría en Gestión Financiera (Universidad EAN)** y adaptado como caso reproducible de portafolio para roles de Ciencia de Datos, Analítica Financiera y Econometría Aplicada.

Distribuido bajo la [Licencia MIT](LICENSE).
