source("data/dependencies.R")

# Read data ---------------------------------------------------------------
emis_tbl <- read_csv("data/data.csv")

# Read model --------------------------------------------------------------

forecast_mod <- read_rds("data/forecast_mod.rds")
