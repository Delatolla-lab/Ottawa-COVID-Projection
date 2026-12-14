# Convert wastewater measurements to numeric values.
# Preserve zeros and explicitly identify untested samples.
parse_ww_numeric <- function(x) {

  x <- trimws(as.character(x))

  x[x %in% c("Not tested", "")] <- NA_character_

  numeric_x <- suppressWarnings(as.numeric(x))

  invalid <- !is.na(x) & !is.finite(numeric_x)

  if (any(invalid)) {
    stop(
      "Unexpected wastewater measurement values: ",
      paste(unique(x[invalid]), collapse = ", ")
    )
  }

  if (any(numeric_x < 0, na.rm = TRUE)) {
    stop("Negative wastewater measurement detected.")
  }

  return(numeric_x)
}

# Calculate trailing rolling means over calendar-day windows.
# Missing observations are excluded and zeros are preserved.

calendar_rolling_mean <- function(
    dates,
    values,
    window_days = 7,
    min_obs = 2
) {

  dates <- as.Date(dates)

  if (length(dates) != length(values)) {
    stop("Dates and values must have the same length.")
  }

  if (anyNA(dates)) {
    stop("Missing dates in rolling mean calculation.")
  }

  if (is.unsorted(dates)) {
    stop("Dates must be sorted chronologically.")
  }

  if (anyDuplicated(dates) > 0) {
    stop("Duplicate dates in rolling mean calculation.")
  }

  vapply(
    seq_along(dates),
    function(i) {

      window_start <- dates[i] - (window_days - 1)

      in_window <- dates >= window_start &
                   dates <= dates[i]

      valid_values <- values[
        in_window & is.finite(values)
      ]

      if (length(valid_values) < min_obs) {
        return(NA_real_)
      }

      mean(valid_values)
    },
    FUN.VALUE = numeric(1)
  )
}
# Calculate percentage change between two consecutive
# non-overlapping calendar-day windows.

calendar_period_change <- function(
    dates,
    values,
    window_days = 7,
    min_obs = 2
) {

  dates <- as.Date(dates)

  current_mean <- calendar_rolling_mean(
    dates,
    values,
    window_days,
    min_obs
  )

  vapply(
    seq_along(dates),
    function(i) {

      previous_start <- dates[i] - (2 * window_days - 1)
      previous_end <- dates[i] - window_days

      previous_values <- values[
        dates >= previous_start &
        dates <= previous_end &
        is.finite(values)
      ]

      if (
        length(previous_values) < min_obs ||
        !is.finite(current_mean[i])
      ) {
        return(NA_real_)
      }

      previous_mean <- mean(previous_values)

      if (previous_mean == 0) {
        return(NA_real_)
      }

      (current_mean[i] - previous_mean) /
        previous_mean * 100
    },
    FUN.VALUE = numeric(1)
  )
}

# Script to clean wastewater data
wastewater_prep <- function(data) {

  data_clean <- data %>%
    rename(
      date = "sampleDate",
      N1 = "covN1_nPMMoV_meanNr",
      N2 = "covN2_nPMMoV_meanNr",
      InfA = "InfA_copies_per_pep_copies_avg",
      InfB = "InfB_copies_per_pep_copies_avg",
      RSV = "RSV_copies_per_pep_copies_avg"
    ) %>%
    select(
      date, N1, N2, InfA, InfB, RSV,
      qualityFlag, reportDate
    ) %>%
    mutate(
      date = as.Date(date),
      reportDate = as.Date(reportDate),
      N1 = parse_ww_numeric(N1),
      N2 = parse_ww_numeric(N2),
      InfA = parse_ww_numeric(InfA),
      InfB = parse_ww_numeric(InfB),
      RSV = parse_ww_numeric(RSV)
    ) %>%
    filter(!is.na(date)) %>%
    arrange(date) %>%

    # Calculate the mean SARS-CoV-2 signal
    mutate(
      N1_N2_avg = (N1 + N2) / 2
    ) %>%

    # Preserve existing SARS-CoV-2 quality control rules
    mutate(
      N1_N2_avg_clean = ifelse(
        !is.na(qualityFlag) & qualityFlag == TRUE,
        NA_real_,
        N1_N2_avg
      ),
      N1_N2_avg_omit = ifelse(
        !is.na(qualityFlag) & qualityFlag == TRUE,
        N1_N2_avg,
        NA_real_
      )
    )

  # Ensure unique sampling dates
  if (anyDuplicated(data_clean$date) > 0) {
    stop("Duplicate wastewater sampling dates detected.")
  }

  data_final <- data_clean %>%

    # Calculate daily relative change between
    # consecutive valid observations
    mutate(
      viral_roc_daily = ifelse(
        is.finite(N1_N2_avg_clean) &
          is.finite(lag(N1_N2_avg_clean)) &
          lag(N1_N2_avg_clean) > 0 &
          as.numeric(date - lag(date)) > 0,

        (
          (N1_N2_avg_clean - lag(N1_N2_avg_clean)) /
            lag(N1_N2_avg_clean)
        ) / as.numeric(date - lag(date)),

        NA_real_
      )
    ) %>%

    # SARS-CoV-2 calendar-day rolling means
    mutate(
      N1_N2_5_day = calendar_rolling_mean(
        date, N1_N2_avg_clean,
        window_days = 5,
        min_obs = 2
      ),

      N1_N2_7_day = calendar_rolling_mean(
        date, N1_N2_avg_clean,
        window_days = 7,
        min_obs = 2
      ),

      N1_N2_10_day = calendar_rolling_mean(
        date, N1_N2_avg_clean,
        window_days = 10,
        min_obs = 3
      )
    ) %>%

    # Average daily relative change over 10 calendar days
    mutate(
      avg_viral_roc_10_day = calendar_rolling_mean(
        date, viral_roc_daily,
        window_days = 10,
        min_obs = 3
      )
    ) %>%

    # Percentage change between consecutive
    # non-overlapping calendar-day windows
    mutate(
      change_N1_N2_5_day = calendar_period_change(
        date, N1_N2_avg_clean,
        window_days = 5,
        min_obs = 2
      ),

      change_N1_N2_7_day = calendar_period_change(
        date, N1_N2_avg_clean,
        window_days = 7,
        min_obs = 2
      ),

      change_N1_N2_10_day = calendar_period_change(
        date, N1_N2_avg_clean,
        window_days = 10,
        min_obs = 3
      )
    ) %>%

    # Influenza A calendar-day rolling mean
    mutate(
      InfA_7_day = calendar_rolling_mean(
        date, InfA,
        window_days = 7,
        min_obs = 2
      )
    ) %>%

    # Influenza B calendar-day rolling mean
    mutate(
      InfB_7_day = calendar_rolling_mean(
        date, InfB,
        window_days = 7,
        min_obs = 2
      )
    ) %>%

    # RSV calendar-day rolling mean
    mutate(
      RSV_7_day = calendar_rolling_mean(
        date, RSV,
        window_days = 7,
        min_obs = 2
      )
    )

  return(data_final)
}

# Script to merge wastewater data into covid data
merge_data <- function(data1, data2) {
  data1 %>%
    full_join(data2, by = "date") %>%
    arrange(date) %>%
  
    # create 5, 7, 10 day rolling avgs of reported new cases, new community cases, & active cases
    mutate(
      observed_new_cases_5_day =
        rollapply(
          observed_new_cases, width=5,
          FUN=function(x) mean(x, na.rm=TRUE),
          by=1, by.column=TRUE, partial=FALSE,
          fill=NA, align="center"),
      observed_new_cases_7_day =
        rollapply(
          observed_new_cases, width=7,
          FUN=function(x) mean(x, na.rm=TRUE),
          by=1, by.column=TRUE, partial=FALSE,
          fill=NA, align="center"),
      observed_new_cases_10_day =
        rollapply(
          observed_new_cases, width=10,
          FUN=function(x) mean(x, na.rm=TRUE),
          by=1, by.column=TRUE, partial=FALSE,
          fill=NA, align="center"),
      observed_new_episodes_5_day =
        rollapply(
          observed_new_episodes, width=5,
          FUN=function(x) mean(x, na.rm=TRUE),
          by=1, by.column=TRUE, partial=FALSE,
          fill=NA, align="center"),
      observed_new_episodes_7_day =
        rollapply(
          observed_new_episodes, width=7,
          FUN=function(x) mean(x, na.rm=TRUE),
          by=1, by.column=TRUE, partial=FALSE,
          fill=NA, align="center"),
      observed_new_episodes_10_day =
        rollapply(
          observed_new_episodes, width=10,
          FUN=function(x) mean(x, na.rm=TRUE),
          by=1, by.column=TRUE, partial=FALSE,
          fill=NA, align="center"),
      observed_new_community_cases_5_day =
        rollapply(
          observed_new_community_cases, width=5,
          FUN=function(x) mean(x, na.rm=TRUE),
          by=1, by.column=TRUE, partial=FALSE,
          fill=NA, align="center"),
      observed_new_community_cases_7_day =
        rollapply(
          observed_new_community_cases, width=7,
          FUN=function(x) mean(x, na.rm=TRUE),
          by=1, by.column=TRUE, partial=FALSE,
          fill=NA, align="center"),
      observed_new_community_cases_10_day =
        rollapply(
          observed_new_community_cases, width=10,
          FUN=function(x) mean(x, na.rm=TRUE),
          by=1, by.column=TRUE, partial=FALSE,
          fill=NA, align="center"),
      observed_active_cases_5_day =
        rollapply(
          observed_active_cases, width=5,
          FUN=function(x) mean(x, na.rm=TRUE),
          by=1, by.column=TRUE, partial=FALSE,
          fill=NA, align="center"),
      observed_active_cases_7_day =
        rollapply(
          observed_active_cases, width=7,
          FUN=function(x) mean(x, na.rm=TRUE),
          by=1, by.column=TRUE, partial=FALSE,
          fill=NA, align="center"),
      observed_active_cases_10_day =
        rollapply(
          observed_active_cases, width=10,
          FUN=function(x) mean(x, na.rm=TRUE),
          by=1, by.column=TRUE, partial=FALSE,
          fill=NA, align="center")
    ) %>%
    # create change in 5 day rolling avg of new cases from 5 day rolling avg 5 days ago
    mutate(
      change_new_cases_5_day =
        (observed_new_cases_5_day -
           lag(observed_new_cases_5_day, 5))/lag(observed_new_cases_5_day, 5) *
        100
    ) %>%
    # create change in 7 day rolling avg of new cases from 7 day rolling avg 7 days ago
    mutate(
      change_new_cases_7_day =
        (observed_new_cases_7_day -
           lag(observed_new_cases_7_day, 7))/lag(observed_new_cases_7_day, 7) *
        100
    ) %>%
    # create change in 7 day rolling avg of new cases from 10 day rolling avg 10 days ago
    mutate(
      change_new_cases_10_day =
        (observed_new_cases_10_day -
           lag(observed_new_cases_10_day, 10))/lag(observed_new_cases_10_day, 10) *
        100
    )
}

# Script to clean long wastewater data
ww_long_prep <- function(data){
  data_cleaned <- data %>%
    select(analysisDate, type, aggregation, value) %>%
    rename(date = "analysisDate") %>%
    mutate(date = as.Date(date)) %>%
    spread(type, value) %>%
    select(date, aggregation, covN1, covN2, varB117, var_delta, varC2811T)
  return(data_cleaned)
}
