kaplan_meier <- function(time, event) {
  time <- .numeric_vector(time, "time")
  event <- .numeric_vector(event, "event")
  if (length(time) != length(event)) {
    stop("`time` and `event` must have equal lengths.", call. = FALSE)
  }
  if (any(time < 0)) stop("`time` must be nonnegative.", call. = FALSE)
  if (any(!event %in% c(0, 1))) {
    stop("`event` must contain only 0 (censored) and 1 (event).",
         call. = FALSE)
  }
  event_times <- sort(unique(time[event == 1]))
  survival <- 1
  greenwood_sum <- 0
  rows <- lapply(event_times, function(current_time) {
    risk <- sum(time >= current_time)
    events <- sum(time == current_time & event == 1)
    survival <<- survival * (1 - events / risk)
    if (risk == events) {
      variance <- NA_real_
    } else {
      greenwood_sum <<- greenwood_sum +
        events / (as.double(risk) * (risk - events))
      variance <- survival^2 * greenwood_sum
    }
    data.frame(time = current_time, risk = risk, events = events,
               survival = survival, variance = variance)
  })
  if (length(rows) == 0L) {
    return(data.frame(time = numeric(), risk = integer(), events = integer(),
                      survival = numeric(), variance = numeric()))
  }
  do.call(rbind, rows)
}

rmst <- function(time, event, tau) {
  time <- .numeric_vector(time, "time")
  event <- .numeric_vector(event, "event")
  if (length(time) != length(event)) {
    stop("`time` and `event` must have equal lengths.", call. = FALSE)
  }
  if (any(time < 0) || any(!event %in% c(0, 1))) {
    stop("`time` must be nonnegative and `event` must be binary.",
         call. = FALSE)
  }
  tau <- .scalar_number(tau, "tau", lower = 0, lower_open = TRUE)
  if (tau > max(time)) {
    stop("`tau` must not exceed the maximum observed follow-up time.",
         call. = FALSE)
  }
  curve <- kaplan_meier(time, event)
  area <- 0
  last_time <- 0
  survival <- 1
  for (i in seq_len(nrow(curve))) {
    current_time <- curve$time[i]
    if (current_time >= tau) break
    area <- area + (current_time - last_time) * survival
    survival <- curve$survival[i]
    last_time <- current_time
  }
  area + (tau - last_time) * survival
}
