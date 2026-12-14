library(tidyverse)
library(lubridate)
library(zoo)

source("R/wastewater.R")

# Import source data
ww_data <- read.csv(
  "https://raw.githubusercontent.com/Big-Life-Lab/PHESD/main/Wastewater/Ottawa/Data/wastewater_virus.csv"
)

message("=== SOURCE DATA STRUCTURE ===")

print(colnames(ww_data))
print(dim(ww_data))

# Inspect original pathogen columns
pathogen_columns <- c(
  "covN1_nPMMoV_meanNr",
  "covN2_nPMMoV_meanNr",
  "InfA_copies_per_pep_copies_avg",
  "InfB_copies_per_pep_copies_avg",
  "RSV_copies_per_pep_copies_avg"
)

for (column in pathogen_columns) {

  message("\n=== RAW COLUMN: ", column, " ===")

  x <- ww_data[[column]]

  print(class(x))

  numeric_x <- suppressWarnings(
    as.numeric(as.character(x))
  )

  invalid_values <- unique(
    x[!is.na(x) & is.na(numeric_x)]
  )

  message("Non-numeric values:")
  print(invalid_values)
}

# Prepare wastewater data
ww_clean <- wastewater_prep(ww_data) %>%
  arrange(date)

message("\n=== DATE STRUCTURE ===")

message("First date: ", min(ww_clean$date))
message("Last date: ", max(ww_clean$date))
message("Number of rows: ", nrow(ww_clean))
message("Duplicate dates: ", sum(duplicated(ww_clean$date)))

message("Intervals between consecutive rows:")
print(table(as.numeric(diff(ww_clean$date))))

# Inspect quality flags
message("\n=== QUALITY FLAGS ===")

print(
  table(
    ww_clean$qualityFlag,
    useNA = "always"
  )
)

message("Flagged observations:")

print(
  tail(
    ww_clean %>%
      filter(!is.na(qualityFlag), qualityFlag == TRUE) %>%
      select(date, N1, N2, InfA, InfB, RSV, qualityFlag),
    20
  )
)

# Compare pathogen data availability and amplitude
pathogens <- c(
  "N1_N2_avg_clean",
  "InfA",
  "InfB",
  "RSV"
)

for (pathogen in pathogens) {

  message("\n=== PATHOGEN: ", pathogen, " ===")

  x <- ww_clean[[pathogen]]

  valid <- is.finite(x)
  positive <- valid & x > 0

  message("Valid observations: ", sum(valid))
  message("Missing observations: ", sum(is.na(x)))
  message("Zero observations: ", sum(valid & x == 0))
  message("Negative observations: ", sum(valid & x < 0))
  message("Positive observations: ", sum(positive))

  if (any(valid)) {

    message(
      "First valid observation: ",
      min(ww_clean$date[valid])
    )

    message(
      "Latest valid observation: ",
      max(ww_clean$date[valid])
    )

    message("Distribution of valid observations:")

    print(summary(x[valid]))
  }

  if (any(positive)) {

    message("Positive signal quantiles:")

    print(
      quantile(
        x[positive],
        probs = c(0, 0.01, 0.05, 0.25,
                  0.5, 0.75, 0.95, 0.99, 1)
      )
    )

    message(
      "Positive observations converted to zero ",
      "using multiplier 1000000: ",
      sum(x[positive] * 1000000 < 1)
    )
  }

  message("Recent observations:")

  print(
    tail(
      ww_clean %>%
        filter(is.finite(.data[[pathogen]])) %>%
        select(date, all_of(pathogen), qualityFlag),
      15
    )
  )

  message("Annual data availability:")

  print(
    ww_clean %>%
      group_by(year = year(date)) %>%
      summarise(
        observations = sum(is.finite(.data[[pathogen]])),
        positive = sum(
          is.finite(.data[[pathogen]]) &
            .data[[pathogen]] > 0
        ),
        .groups = "drop"
      )
  )
}
# Assess historical changes in sampling frequency
message("\n=== HISTORICAL SAMPLING FREQUENCY ===")

weekly_sampling <- ww_clean %>%
  mutate(
    week = floor_date(
      date,
      unit = "week",
      week_start = 1
    )
  ) %>%
  group_by(week) %>%
  summarise(
    sampling_dates = n_distinct(date),
    SARS_CoV_2 = sum(is.finite(N1_N2_avg_clean)),
    Influenza_A = sum(is.finite(InfA)),
    Influenza_B = sum(is.finite(InfB)),
    RSV = sum(is.finite(RSV)),
    .groups = "drop"
  )

message("Weekly sampling frequency distribution:")

print(
  table(weekly_sampling$sampling_dates)
)

message("Annual sampling frequency summary:")

print(
  weekly_sampling %>%
    group_by(year = year(week)) %>%
    summarise(
      weeks_with_records = n(),
      mean_samples_per_week = mean(sampling_dates),
      median_samples_per_week = median(sampling_dates),
      min_samples_per_week = min(sampling_dates),
      max_samples_per_week = max(sampling_dates),
      mean_SARS_CoV_2 = mean(SARS_CoV_2),
      mean_Influenza_A = mean(Influenza_A),
      mean_RSV = mean(RSV),
      .groups = "drop"
    )
)

message("Sampling frequency during the latest 12 weeks:")

print(
  tail(weekly_sampling, 12),
  n = 12
)
