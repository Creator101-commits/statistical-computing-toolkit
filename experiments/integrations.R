read_export <- function(name, keys, required, numeric_fields) {
  data <- read.csv(file.path(args[[1]], paste0(name, "_predictions.csv")), stringsAsFactors = FALSE)
  stopifnot(nrow(data) > 0, all(c(keys, required, numeric_fields, "schema_version", "split") %in% names(data)),
            all(data$schema_version == 1), all(data$split == "test"),
            !anyDuplicated(data[keys]), !anyNA(data[keys]),
            all(vapply(data[keys], function(x) all(nzchar(trimws(x))), logical(1))),
            all(vapply(data[numeric_fields], function(x) is.numeric(x) && all(is.finite(x)), logical(1))))
  data
}
ca <- read_export("causal", "observation_id", "outcome",
                  c("treatment", "estimated_effect", "assignment_probability"))
stopifnot(all(ca$treatment %in% 0:1), all(ca$outcome[!is.na(ca$outcome)] %in% 0:1),
          all(ca$assignment_probability == .85), all(abs(ca$estimated_effect) <= 1))
observed <- subset(ca, !is.na(outcome))
arms <- factor(observed$treatment, levels = c(1, 0))
contrast <- prop_test(as.numeric(tapply(observed$outcome, arms, sum)), as.numeric(table(arms)))
write_result(data.frame(total = nrow(ca), observed = nrow(observed), treated = sum(observed$treatment),
                        risk_difference = contrast$estimate, lower = contrast$lower, upper = contrast$upper,
                        mean_estimated_effect = mean(ca$estimated_effect)), "causal.csv")

fc <- read_export("forecast", c("series_id", "forecast_origin", "horizon", "interval_level"),
                  c("target_date", "observed"), c("predicted", "lower", "upper", "interval_level", "horizon"))
stopifnot(all(fc$upper >= fc$lower), all(fc$interval_level > 0 & fc$interval_level < 1),
          all(fc$horizon >= 1), all(is.na(fc$observed) | is.finite(fc$observed)),
          all(as.Date(fc$target_date) - as.Date(fc$forecast_origin) == fc$horizon))
metrics <- function(data, actual, pred, lo, hi, keys) {
  available <- !is.na(data[[actual]])
  detail <- data.frame(rows = 1, measured = as.numeric(available),
                       error = abs(data[[actual]] - data[[pred]]),
                       width = data[[hi]] - data[[lo]],
                       covered = as.numeric(data[[actual]] >= data[[lo]] & data[[actual]] <= data[[hi]]))
  detail$width[!available] <- NA_real_
  totals <- aggregate(detail, data[keys], sum, na.rm = TRUE)
  for (k in c("error", "width", "covered")) totals[[k]] <- totals[[k]] / totals$measured
  totals
}
for (key in c("series_id", "horizon")) {
  write_result(metrics(fc, "observed", "predicted", "lower", "upper", c(key, "interval_level")),
               paste0("forecast_", key, ".csv"))
}
eta <- read_export("eta", "trip_id", c("departure_time_utc", "model_version", "actual_duration_s"),
                   c("origin_zone", "destination_zone", "predicted_duration_s", "lower_s", "upper_s"))
actual <- eta$actual_duration_s
stopifnot(all(eta$origin_zone %in% 1:263), all(eta$destination_zone %in% 1:263),
          all(eta$predicted_duration_s > 0), all(eta$lower_s <= eta$upper_s),
          all(is.na(actual) | (is.finite(actual) & actual > 0)), all(nzchar(eta$model_version)),
          all(grepl("Z$", eta$departure_time_utc)),
          !anyNA(as.POSIXct(eta$departure_time_utc, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))
write_result(metrics(eta, "actual_duration_s", "predicted_duration_s", "lower_s", "upper_s",
                     "model_version"), "eta.csv")
