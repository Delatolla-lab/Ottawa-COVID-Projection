
# This file pulls COVID-19 data from Open Ottawa and prepares a dataset
# for visualization and projection simulations.

## Load libraries
library(tidyverse)
library(jsonlite)
library(tidyr)
library(lubridate)
library(stats)
library(zoo)
library(stringr)

## Source script
source("R/open_ottawa_scripts.R")

## Function to retrieve all ArcGIS records
fetch_arcgis <- function(base_url, page_size = 1000) {

  offset <- 0
  pages <- list()

  repeat {

    url <- paste0(
      base_url,
      "/query?where=1%3D1",
      "&outFields=*",
      "&returnGeometry=false",
      "&orderByFields=OBJECTID",
      "&resultOffset=", offset,
      "&resultRecordCount=", page_size,
      "&f=json"
    )


# Retry temporary ArcGIS connection failures
response <- NULL
max_attempts <- 5

for (attempt in seq_len(max_attempts)) {

  response <- tryCatch(
    jsonlite::fromJSON(url),
    error = function(e) {
      message(
        "ArcGIS request failed (attempt ",
        attempt, "/", max_attempts, "): ",
        conditionMessage(e)
      )
      NULL
    }
  )

  if (!is.null(response)) {
    break
  }

  if (attempt < max_attempts) {
    wait_time <- 10 * 2^(attempt - 1)

    message(
      "Retrying in ", wait_time, " seconds..."
    )

    Sys.sleep(wait_time)
  }
}

if (is.null(response)) {
  stop(
    "ArcGIS request failed after ",
    max_attempts,
    " attempts. URL: ", url
  )
}


    if (!is.null(response$error)) {
      stop(
        "ArcGIS API error: ",
        response$error$message,
        " | URL: ", url
      )
    }

    records <- response$features$attributes

    if (is.null(records) || nrow(records) == 0) {
      break
    }

    pages[[length(pages) + 1]] <- records

    offset <- offset + nrow(records)

    if (!isTRUE(response$exceededTransferLimit)) {
      break
    }
  }

  if (length(pages) == 0) {
    stop("No data retrieved from: ", base_url)
  }

  data <- dplyr::bind_rows(pages)

  message("Retrieved ", nrow(data), " records from ", base_url)

  return(list(features = list(attributes = data)))
}

## Pull JSON objects from Open Ottawa
ottawa_case_data <- fetch_arcgis(
  "https://services.arcgis.com/G6F8XLCl5KtAlZ2G/arcgis/rest/services/COVID_19_Cases_and_Deaths_Ottawa/FeatureServer/0"
)

ottawa_test_data <- fetch_arcgis(
  "https://services.arcgis.com/G6F8XLCl5KtAlZ2G/arcgis/rest/services/Ottawa_Residents_Tested/FeatureServer/0"
)

## Load historical adjusted case data
adjusted_episodes <- read_csv(
  "Data/Observed data/OPH_Adjusted_Episodes_Historical.csv",
  show_col_types = FALSE
) %>%
  mutate(date = as.Date(date))

## Pull data from objects to generate dataset
ott_observed <- data_creation(
  ottawa_case_data,
  ottawa_test_data
)[["data"]] %>%
  full_join(adjusted_episodes, by = "date") %>%
  filter(date >= "2020-03-01") %>%
  arrange(date)

## Display latest available date
message("Latest available date: ", max(ott_observed$date, na.rm = TRUE))

## Export data as csv file
write.csv(
  ott_observed,
  "Data/Observed data/OPH_Observed_COVID_Data.csv"
)
