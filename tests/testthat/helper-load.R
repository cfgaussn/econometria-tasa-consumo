suppressPackageStartupMessages({
  library(here)
  library(lmtest)
  library(sandwich)
  library(car)
  library(tseries)
})

source(here::here("R", "data_validation.R"))
source(here::here("R", "econometria_hac.R"))
