
# Set number of cores to use fitting the model
options(mc.cores = 4)

library(ggplot2)
library(EpiNow2)
library(tidyverse)
library(lubridate)
library(zoo)

source("R/open_ottawa_scripts.R")
source("R/wastewater.R")
source("R/epinow_functions.R")

# Date setback variables
time_to_set_back <- -7
measure_to_set_back <- "months"

# Import wastewater data
ww_data <- read.csv(
  "https://raw.githubusercontent.com/Big-Life-Lab/PHESD/main/Wastewater/Ottawa/Data/wastewater_virus.csv"
)

ww_clean <- wastewater_prep(ww_data) %>%
  select(date, N1_N2_avg, N1_N2_avg_clean) %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

# Validate wastewater input data
if (nrow(ww_clean) == 0) {
  stop("No wastewater data available.")
}

if (anyNA(ww_clean$date)) {
  stop("Invalid or missing dates in wastewater data.")
}

if (!any(is.finite(ww_clean$N1_N2_avg_clean))) {
  stop("No valid wastewater observations available.")
}

if (anyDuplicated(ww_clean$date) > 0) {
  stop("Duplicate dates detected in wastewater data.")
}

# Set epidemiological distributions
# No additional reporting delay is assumed.
reporting_delay <- NULL

# Generation time: Ganyani et al. (2020)
# Original parameters recovered from EpiNow2 v1.3.2.
#
# EpiNow2 v1.8.0 converts uncertain mean and standard
# deviation parameters into natural Gamma parameters
# using an approximate transformation.
#
# The original epidemiological parameter estimates are
# retained, but numerical equivalence with the previous
# EpiNow2 implementation is not guaranteed.
generation_time <- EpiNow2::Gamma(
  mean = EpiNow2::Normal(
    mean = 3.6352716060355306,
    sd = 0.7109351062333711
  ),
  sd = EpiNow2::Normal(
    mean = 3.075314565037474,
    sd = 0.7695177841309583
  ),
  max = 15
)

# Incubation period: Lauer et al. (2020)
# Original parameters from EpiNow2 v1.3.2
incubation_period <- EpiNow2::LogNormal(
  meanlog = EpiNow2::Normal(
    mean = 1.621,
    sd = 0.0640
  ),
  sdlog = EpiNow2::Normal(
    mean = 0.418,
    sd = 0.0691
  ),
  max = 15
)

# Verify epidemiological distributions
message("Generation time distribution:")
print(generation_time)

message("Incubation period distribution:")
print(incubation_period)


# Generate start date from end date
end_date <- as.Date(last(ww_clean$date))

start_date <- seq(
  as.Date(end_date),
  length = 2,
  by = paste(time_to_set_back, measure_to_set_back)
)[2]

# Generate short-term wastewater projections
ww_forecast <- short_term_forecast(
  data = ww_clean,
  input = "N1_N2_avg_clean",
  start_date = start_date,
  input_multiplier = 1000000,
  omit_last_date = FALSE,
  generation_time = generation_time,
  incubation_period = incubation_period,
  reporting_delay = reporting_delay,
  output = "both",
  horizon = 7,
  CrI = c(0.2, 0.5, 0.9, 0.75)
)

# Record projection metadata
ww_forecast_metadata <- list(
  model_execution_date = Sys.Date(),
  model_start_date = start_date,
  model_end_date = end_date,
  latest_observation_date = max(
    ww_clean$date[!is.na(ww_clean$N1_N2_avg_clean)],
    na.rm = TRUE
  ),
  forecast_end_date = max(
    ww_forecast[["Forecast"]]$date,
    na.rm = TRUE
  ),
  epinow2_version = as.character(
    packageVersion("EpiNow2")
  )
)

# Report projection reference dates
message("=== PROJECTION REFERENCE DATES ===")

message(
  "Model execution date: ",
  ww_forecast_metadata$model_execution_date
)

message(
  "Model start date: ",
  ww_forecast_metadata$model_start_date
)

message(
  "Model end date: ",
  ww_forecast_metadata$model_end_date
)

message(
  "Latest non-missing wastewater observation: ",
  ww_forecast_metadata$latest_observation_date
)

message(
  "Latest forecast date: ",
  ww_forecast_metadata$forecast_end_date
)

message(
  "EpiNow2 version: ",
  ww_forecast_metadata$epinow2_version
)

# Save projections and associated metadata
save(
  ww_forecast,
  ww_forecast_metadata,
  file = "Data/short_term_ww_proj.RData"
)
