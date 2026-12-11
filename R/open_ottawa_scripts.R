
# Extract data frame from JSON object
data_extract <- function(object) {

  if (!is.null(object$error)) {
    stop("ArcGIS API error: ", object$error$message)
  }

  dataframe <- object$features$attributes

  if (is.null(dataframe) || !is.data.frame(dataframe)) {
    stop("No valid attributes found in the JSON response.")
  }

  if (!"Date" %in% names(dataframe)) {
    stop("Date column not found in the dataset.")
  }

  if (is.numeric(dataframe$Date)) {

    dataframe$Date <- as.Date(
      as.POSIXct(
        dataframe$Date / 1000,
        origin = "1970-01-01",
        tz = "UTC"
      )
    )

  } else if (is.character(dataframe$Date)) {

    dataframe$Date <- dataframe$Date %>%
      str_replace("^\\d{2}-", function(x) paste0("20", x)) %>%
      str_sub(1, 10) %>%
      as.Date()
  }

  return(dataframe)
}

# Extract adjusted cases by episode date
adjusted_function <- function(url){
  adjusted_data <- read.csv(url) %>%
    select(Date, Nowcasting.Adjusted.Cases.by.Episode.Date) %>%
    rename(date = "Date",
           adjusted_episode_cases = "Nowcasting.Adjusted.Cases.by.Episode.Date")
  if (grepl("^\\d{2}-", adjusted_data[[1]]) == TRUE){
    adjusted_data[[1]] <- adjusted_data[[1]] %>%
      strtrim(8) %>%
      str_replace("^\\d{2}-", function(x) paste0("20", x)) %>%
      as.Date()
  }
  else{
    adjusted_data[[1]] <- adjusted_data[[1]] %>%
      as.Date()
  }
  return(adjusted_data)
}

# Clean and merge JSON objects as data frame
data_creation <- function(ottawa_case_data, ottawa_test_data){
  # Prep Ottawa testing data
  test_prep <- function(ottawa_test_data) {
    ottawa_test <- data_extract(ottawa_test_data)
ottawa_test %>%
  select(-any_of(c("OBJECTID", "ObjectId"))) %>%
  rename(
    date = "Date",
    num_non_ltch_tests = "Number_of_Tests__Excluding_LTCH",
    non_ltch_pct_positivity = "Daily___Positivity__Excluding_LTCH",
    num_ltch_tests = "Number_of_Tests_in_LTCH",
    ltch_pct_positivity = "LTCH_Daily___Positivity"
  ) %>%
  arrange(date) %>%
      mutate(
        non_ltch_pct_positivity = non_ltch_pct_positivity/100,
        ltch_pct_positivity = ltch_pct_positivity/100,
        observed_pct_positivity = (
          (num_non_ltch_tests*non_ltch_pct_positivity) +
            (num_ltch_tests * ltch_pct_positivity)
        )/(num_non_ltch_tests + num_ltch_tests)*100
      ) %>%
      filter(date >= "2020-03-17") %>%
      # add moving average for pct positivity
      mutate(
        pct_positivity_7_day =
          rollapply(observed_pct_positivity, width=7,
                    FUN=function(x) mean(x, na.rm=TRUE),
                    by=1, by.column=TRUE, partial=TRUE,
                    fill=NA, align="right")
      )
  }
  ottawa_test <- test_prep(ottawa_test_data)
  
  # Prep Ottawa case data & merge with testing data
  case_prep <- function(ottawa_case_data, ottawa_test){
    ottawa_data <- data_extract(ottawa_case_data)
    ottawa_data %>%
      replace(is.na(.),0) %>%
      rename(
        date = "Date",
        observed_new_ICU_p_acute_care = "Cases_Newly_Admitted_to_Hospita",
        observed_census_ICU_p_acute_care = "Cases_Currently_in_Hospital",
        observed_census_ICU = "Cases_Currently_in_ICU",
        observed_cumulative_deaths = "Cumulative_Deaths_by_Date_of_De",
        observed_cumulative_cases = "Cumulative_Cases_by_Episode_Dat",
        observed_new_cases = "Daily_Cases_by_Reported_Date",
        observed_new_episodes = "Daily_Cases_by_Episode_Date",
        observed_active_cases = "Total_Active_Cases_by_Date",
        observed_daily_average_cases =
          "F7_day_Average_of_Newly_Reporte",
        observed_new_cases_community_outbreak =
          "Daily_Cases_Linked_to_a_Communi",
        observed_new_cases_institution_outbreak =
          "Daily_Cases_Linked_to_an_Instit",
        observed_new_cases_sporadic =
          "Daily_Cases_Not_Linked_to_an_Ou"
      ) %>%
      arrange(date) %>%
      mutate(observed_census_acute_care =
               observed_census_ICU_p_acute_care - observed_census_ICU,
             observed_new_deaths = 
               as.numeric(observed_cumulative_deaths) - lag(as.numeric(observed_cumulative_deaths)),
             cumulative_hosp =
               cumsum(observed_new_ICU_p_acute_care),
             observed_new_community_cases =
               observed_new_cases_community_outbreak +
               observed_new_cases_sporadic) %>%
      full_join(ottawa_test, by = "date") %>%
      select(date, everything())
  }
  ottawa_data <- case_prep(ottawa_case_data, ottawa_test)
  
  # Run linear regression to generate multiplier value
  regression <- function(ottawa_data){
    ott_regression <- lm(
      observed_new_cases ~ 0 + observed_new_community_cases + # set y-intercept to 0
        observed_new_community_cases*observed_pct_positivity,
      data = ottawa_data
    )
    return(ott_regression)
  }
  ott_regression <- regression(ottawa_data)
  
  alpha <- (ott_regression[[1]][[3]]/ott_regression[[1]][[1]])
  multiplier <- 1 + (alpha*ottawa_data[["observed_pct_positivity"]])
  
  # Use multiplier value to generate adjusted new cases & active cases
  adjusted <- function(ottawa_data, alpha, multiplier){
    ottawa_data %>%
      mutate(
        adjusted_new_episodes = (multiplier*observed_new_community_cases) + 
          observed_new_cases_institution_outbreak,
        adjusted_active_cases = (multiplier*observed_active_cases)
      )
  }
  ottawa_data <- adjusted(ottawa_data, alpha, multiplier)
  list <- list(ottawa_data, ott_regression, alpha, multiplier)
  names(list) <- c("data", "regression", "alpha", "multiplier")
  return(list)
}
