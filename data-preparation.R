read_pathogen_estimates <- function(path) {
  source <- new.env(parent = emptyenv())
  load(path, envir = source)
  data <- as.data.frame(source$df)
  columns <- c("location_id", "location_name", "measure_name", "age_group_name",
               "metric_name", "infectious_syndrome", "pathogen", "year_id", "val", "lower", "upper")
  stopifnot(all(c(columns, "sex_name", "cause_name") %in% names(data)))
  eligible <- data$year_id == 2019 & data$sex_name == "All" & data$cause_name == "All causes"
  is_rate <- data$age_group_name == "Age-standardized" & data$metric_name == "Rate"
  is_count <- data$age_group_name == "All Ages" & data$metric_name == "Number"
  estimates <- data[eligible & (is_rate | is_count), columns]
  estimates$display_metric <- ifelse(estimates$metric_name == "Rate", "rate", "number")
  key <- c("location_id", "measure_name", "display_metric", "infectious_syndrome", "pathogen")
  stopifnot(nrow(estimates) > 0, !anyDuplicated(estimates[key]))
  stopifnot(all(is.finite(estimates$val)), all(is.finite(estimates$lower)), all(is.finite(estimates$upper)),
            all(estimates$lower <= estimates$val & estimates$val <= estimates$upper))
  estimates
}
