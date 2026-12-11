
# Retrieve original Ganyani MCMC samples
url <- paste0(
  "https://raw.githubusercontent.com/",
  "epiforecasts/EpiNow2/v1.3.2/data-raw/gi.rds"
)

tmp <- tempfile(fileext = ".rds")
download.file(url, tmp, mode = "wb")

gi <- as.data.frame(readRDS(tmp))

# Verify original parameters
original_parameters <- c(
  mean = median(gi$mean),
  mean_sd = sd(gi$mean),
  sd = median(gi$sd),
  sd_sd = sd(gi$sd)
)

print(original_parameters)

# Convert each MCMC sample to natural gamma parameters
gi$shape <- gi$mean^2 / gi$sd^2
gi$rate <- gi$mean / gi$sd^2

natural_parameters <- c(
  shape_mean = mean(gi$shape),
  shape_median = median(gi$shape),
  shape_sd = sd(gi$shape),
  rate_mean = mean(gi$rate),
  rate_median = median(gi$rate),
  rate_sd = sd(gi$rate),
  correlation = cor(gi$shape, gi$rate)
)

print(natural_parameters)

unlink(tmp)
