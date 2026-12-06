#' Calculate Markov-chain log-likelihood
#'
#' @param to_states A character vector of destination states.
#' @param transition_probabilities A transition-probability matrix.
#' @param from_states Optional character vector of origin states. If `NULL`,
#'   all transitions are assumed to begin with the first state.
#'
#' @return A numeric log-likelihood value.
#'
#' @keywords internal
calculate_log_likelihood <- function(
    to_states,
    transition_probabilities,
    from_states = NULL
) {
  if (is.null(from_states)) {
    stop(
      "`from_states` must be supplied.",
      call. = FALSE
    )
  }

  log_likelihood <- 0

  for (i in seq_along(to_states)) {
    probability <- transition_probabilities[
      from_states[i],
      to_states[i]
    ]

    if (is.na(probability) || probability <= 0) {
      next
    }

    log_likelihood <- log_likelihood + log(probability)
  }

  log_likelihood
}

#' Assign model periods for likelihood calculation
#'
#' @param model An object of class `ms_inhomogeneous`.
#' @param state_values A character vector of state values.
#'
#' @return A character vector assigning each transition to a period.
#'
#' @keywords internal
assign_model_periods <- function(model, state_values) {
  date_values <- model$states$date

  if (model$time_unit == "week") {
    return(
      paste0(
        "Week_",
        lubridate::isoweek(date_values)
      )[-length(date_values)]
    )
  }

  if (model$time_unit == "month") {
    return(
      format(date_values, "%Y-%m")[-length(date_values)]
    )
  }

  if (model$time_unit == "season") {
    month <- as.integer(format(date_values, "%m"))

    period_id <- dplyr::case_when(
      month %in% c(12, 1, 2) ~ "winter",
      month %in% 3:5 ~ "summer",
      month %in% 6:9 ~ "monsoon",
      month %in% 10:11 ~ "post_monsoon"
    )

    return(period_id[-length(period_id)])
  }

  if (model$time_unit %in% c("crop_phase", "custom")) {
    return(
      assign_custom_periods(
        date_values,
        model$period
      )[-length(date_values)]
    )
  }

  stop(
    "Unsupported time unit for model comparison.",
    call. = FALSE
  )
}
