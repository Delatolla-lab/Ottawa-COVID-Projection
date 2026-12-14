short_term_forecast <- function(data,
                                input,
                                input_multiplier = 1,
                                start_date,
                                end_date,
                                omit_last_date = FALSE,
                                generation_time,
                                incubation_period,
                                reporting_delay,
                                horizon = 14,
                                rw = 7,
                                gp = NULL,
                                output = "projections",
                                CrI = c(0.2, 0.5, 0.75, 0.9)
                                
){
  # Format dataset
  if(missing(end_date)) {
    end_date <- max(as.Date(data$date), na.rm = TRUE)
  }
  
  data_formatted <- data %>%
    filter(as.Date(date) >= as.Date(start_date)) %>%
    filter(as.Date(date) <= as.Date(end_date)) %>%
    select(date, all_of(input)) %>%
    rename(confirm = all_of(input)) %>%
    mutate(
      date = as.Date(date),
      confirm = as.integer(confirm * input_multiplier)
    ) %>%
    arrange(date) %>%
    tidyr::complete(
      date = seq.Date(min(date), max(date), by = "day")
    ) %>%
    arrange(date)

  # Check completeness of the daily time series
  message("Total number of days: ", nrow(data_formatted))
  message("Days with observations: ",
          sum(!is.na(data_formatted$confirm)))
  message("Days without observations: ",
          sum(is.na(data_formatted$confirm)))

  
  if(isTRUE(omit_last_date)){
    data_formatted <- data_formatted[data_formatted$date < as.Date(end_date),]
  }
  
  # Run epinow2 sim 
  if (is.null(reporting_delay)) {
    delays <- EpiNow2::delay_opts(incubation_period)
  } else {
    delays <- EpiNow2::delay_opts(
      incubation_period + reporting_delay
    )
  }

  projections <- EpiNow2::epinow(
    data = data_formatted,
    generation_time = EpiNow2::gt_opts(generation_time),
    delays = delays,
    rt = EpiNow2::rt_opts(
      prior = EpiNow2::LogNormal(mean = 2, sd = 0.1),
      rw = rw
    ),
    stan = EpiNow2::stan_opts(
      cores = 4,
      chains = 4,
      samples = 4000
    ),
    gp = gp,
    forecast = EpiNow2::forecast_opts(horizon = horizon),
    CrIs = CrI
  )


  # Extract parameter estimates using the current EpiNow2 API
  forecast_data <- summary(
    projections,
    type = "parameters",
    CrIs = CrI
  )

  # Extract growth estimates
  growth_summary <- summary(
    projections,
    type = "snapshot",
    CrIs = CrI
  )


 # Assess Stan model convergence
message("=== MODEL CONVERGENCE DIAGNOSTICS ===")

stan_fit <- projections$fit

if (is.list(stan_fit)) {
  stan_fit <- stan_fit[["fit"]]
}

if (inherits(stan_fit, "stanfit")) {

  diagnostics <- rstan::summary(stan_fit)$summary

  high_rhat <- which(
    diagnostics[, "Rhat"] > 1.01
  )

  message(
    "Maximum R-hat: ",
    max(diagnostics[, "Rhat"], na.rm = TRUE)
  )

  message(
    "Parameters with R-hat above 1.01: ",
    length(high_rhat)
  )

  if (length(high_rhat) > 0) {

    message(
      "Parameters requiring convergence improvement:"
    )

    print(
      diagnostics[
        high_rhat,
        c("mean", "sd", "n_eff", "Rhat"),
        drop = FALSE
      ]
    )

  }

  message(
    "Minimum effective sample size: ",
    min(diagnostics[, "n_eff"], na.rm = TRUE)
  )

  message("Stan sampler diagnostics:")
  rstan::check_hmc_diagnostics(stan_fit)

} else {

  warning(
    "Stan fit object not found. ",
    "Model convergence could not be assessed."
  )

}

  # Adapt growth indicators to wastewater surveillance
  growth_measures <- cbind(
    measure = as.character(growth_summary$measure),
    estimate = as.character(growth_summary$estimate)
  )
  
  # Remove estimated infections, which are not directly
  # interpretable from normalized wastewater viral signals.
  growth_measures <- growth_measures[
    growth_measures[, "measure"] != "New infections per day",
    ,
    drop = FALSE
  ]
  
  # Adapt terminology without relying on row positions.
  growth_measures[
    growth_measures[, "measure"] == "Expected change in reports",
    "measure"
  ] <- "Expected change in viral amount"

# Report model output
message("EpiNow2 version: ", packageVersion("EpiNow2"))

message(
  "Requested credible intervals: ",
  paste(CrI * 100, collapse = ", "),
  "%"
)

message("Growth summary:")
print(growth_summary)

# Optional diagnostics for future EpiNow2 compatibility checks.
# Set to TRUE when investigating changes in model outputs.
debug_epinow2 <- FALSE

if (debug_epinow2) {

  message("Forecast column names:")
  print(colnames(forecast_data))

  message("Forecast variables:")
  print(unique(forecast_data$variable))

  message("First rows of forecast data:")
  print(head(forecast_data))

  message("=== GROWTH CLASSIFICATION FUNCTIONS ===")

  epi_namespace <- asNamespace("EpiNow2")

  growth_functions <- grep(
    "growth|trend|change",
    ls(epi_namespace, all.names = TRUE),
    value = TRUE,
    ignore.case = TRUE
  )

  print(growth_functions)

  for (function_name in growth_functions) {

    obj <- get(function_name, envir = epi_namespace)

    if (is.function(obj)) {
      message("Function: ", function_name)
      print(obj)
    }

  }

}
  # Verify that all requested credible intervals are available
  required_columns <- c(
    paste0("lower_", round(CrI * 100)),
    paste0("upper_", round(CrI * 100))
  )

  missing_columns <- setdiff(
    required_columns,
    colnames(forecast_data)
  )

  if (length(missing_columns) > 0) {
    stop(
      "Missing credible interval columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }

  # Preserve the original output structure
  if (output == "projections") {

    forecast <- forecast_data

  } else if (output == "estimates") {

    forecast <- list(
      "Growth summary" = growth_measures,
      "Growth estimates" = growth_summary$numeric_estimate
    )

  } else if (output == "both") {

    forecast <- list(
      "Forecast" = forecast_data,
      "Growth summary" = growth_measures,
      "Growth estimates" = growth_summary$numeric_estimate
    )

  } else {

    stop("Invalid output type: ", output)

  }

  return(forecast)
}

short_term_plot <- function(interval_num=40,
                            projections,
                            levels = c("historic", "forecast"),
                            obs_data,
                            obs_column,
                            forecast_type,
                            start_date = first(as.Date(projections$date)),
                            ylab,
                            title,
                            CrI = 75, # credible interval percentage to plot. CrI should be present in forecast.
                            scale = FALSE,
                            tick_period = "1 week",
                            tick_labels_date = "%b %d",
                            annotation_text = "*Shaded area represents the 75% credible region",
                            CrIp = 25
                            
                            
){
  # Stop function if CrI not present in forecast
  cr_upper <- paste0("upper_", CrI)
  cr_lower <- paste0("lower_", CrI)
  
  if(!(cr_upper %in% colnames(projections)) ||
     !(cr_lower %in% colnames(projections))){
    stop("The ",paste0(CrI, "% "), "credible interval is not included in the projections.")
  }
  
  
  # Filter data based on forecast type and remove 50% CI
  projections <- projections %>%
    filter(variable == as.character(forecast_type)) %>%
    select(c(date, type, median, mean, sd, as.character(cr_upper), as.character(cr_lower)))
  
  # Set types to levels indicated in function call
  projections$type[projections$date <= as.Date(last(obs_data$date))] <-
    as.character(levels[[1]])
  
  projections$type[projections$date > as.Date(last(obs_data$date))] <-
    as.character(levels[[2]])
  
  projections$type <- factor(projections$type, levels =
                               c(as.character(levels[[1]]), as.character(levels[[2]])))

  # set up CrI index
  CrIs <- CrI
  index <- 1
  
  # Set up ggplot object
  plot<- 
    ggplot(projections[as.Date(projections$date) >= as.Date(start_date),],
           aes(x = date, col = type, fill = type))
  
  # Add observed data if R or growth rate is not specified


  obs_plot <- filter(obs_data, as.Date(date) >= start_date)
  y_col <- obs_plot[[as.character(obs_column)]]
  if(forecast_type != as.character("R") &
     forecast_type != as.character("growth_rate")){
    plot <- plot +
      geom_col(data = 
                 obs_plot[as.Date(obs_plot$date) >= as.Date(start_date),],
               aes(x = as.Date(date),
                   y = y_col,
                   text = paste("Observed:",
                                y_col)),
               fill = "#008080", col = "white", alpha = 0.5,
               show.legend = FALSE, na.rm = TRUE)
  }
  
  # plot v line for last observed date
  historic <- projections[projections$type == levels[[1]],]
  plot <- plot +
    geom_vline(
      xintercept = 
        as.numeric(last(historic$date)),
      linetype = 2)
  
  # plot median line
  plot <- plot +
    geom_line(aes(y = median),
              lwd = 0.9)
  
  # plot CrIs
 
  bottom <- paste0("lower_", CrI)
  top <- paste0("upper_", CrI)

  plot <- plot + geom_ribbon(
    ggplot2::aes(
      ymin = .data[[bottom]],
      ymax = .data[[top]]
    ),
    alpha = 0.2,
    linewidth = 0.05
  )

  # Set custom palette
  palette <- brewer.pal(name = "Dark2", n = 8)[c(1,3)]
  
  # add plot theming
  plot <- plot +
    theme(
      panel.background = element_blank(),
      panel.grid.major.y = element_line(colour = "grey"),
      axis.line.x = element_line(colour = "grey"),
      legend.position = "bottom",
      legend.title = element_blank(),
      plot.title = element_text(hjust = 0.5)) +
    scale_color_manual(values = palette) +
    scale_fill_manual(values = palette) +
    labs(y = ylab, x = "Date", col = "Type", fill = "Type", title = title) +
    expand_limits(y = c(-0.4, 0.8)) + 
    scale_x_date(expand = c(0,0), date_breaks = tick_period,
                 date_labels = tick_labels_date) +
    scale_y_continuous(expand = c(0, 0)) 
  
  # Convert to plotly object
  plot <- plotly::ggplotly(plot, tooltip = c("date", "text", "median",
                                             paste0("lower", "_", CrIs), paste0("upper", "_", CrIs)))
  
  
  # Set date display constraints
  if(as.numeric(as.Date(first(projections$date))) > as.Date(last(projections$date) - interval_num)){
    a <- as.numeric(as.Date(first(projections$date)))
  }
  else{
    a <- as.numeric(as.Date(last(projections$date) - interval_num)) 
  }
  b <- as.numeric(as.Date(last(projections$date)))
  
  # Format legend layout & add annotation
  plot <- plotly::layout(plot,
                         xaxis = list( 
                           range = c(a,b)), 
                         legend = list(
                           #orientation = "h",
                           x = 0.02, y = 1
                         ),
                         annotations = list(
                           x = 1, y = -.18, text = annotation_text, 
                           showarrow = F, xref='paper', yref='paper', 
                           xanchor='right', yanchor='auto', xshift=0, yshift=0,
                           font=list(size=10)
                         ),
                         dragmode = "pan"
  )
  
  
  
  if(isTRUE(scale)){
    tmp <- 1.75*max(projections$mean, na.rm = TRUE)
    plot <- layout(plot, 
                   yaxis = list(range = c(0, tmp)))
  }
  
  return(plot)
}
