#' Define hydroclimatic states
#'
#' Converts a time-ordered data frame into a validated categorical state
#' sequence using a predefined state column, static thresholds, dynamic
#' thresholds, or a custom expression.
#'
#' @param data A data frame containing time-ordered observations.
#' @param date Name of the date or time column.
#' @param state Optional name of an existing state column.
#' @param variable Optional name of the variable used for classification.
#' @param threshold Optional static threshold value.
#' @param breaks Optional breakpoints for multi-state classification.
#' @param labels Optional state labels.
#' @param rule Classification rule.
#' @param dynamic_variable Optional variable used as a dynamic threshold.
#' @param comparison Comparison operator for dynamic thresholds.
#' @param expression Optional R expression returning state labels.
#' @param group Optional grouping variable, such as district or station.
#' @param time_unit Temporal resolution of the state sequence.
#' @param period Optional period table for crop phases or custom periods.
#' @param na_action Action for missing values.
#'
#' @return An object of class `ms_states`.
#' @export
define_states <- function(
    data,
    date,
    state = NULL,
    variable = NULL,
    threshold = NULL,
    breaks = NULL,
    labels = NULL,
    rule = c(
      "predefined",
      "static_threshold",
      "dynamic_threshold",
      "custom_expression",
      "quantile",
      "multi_state"
    ),
    dynamic_variable = NULL,
    comparison = c(">", ">=", "<", "<=", "=="),
    expression = NULL,
    group = NULL,
    time_unit = c("day", "week", "month", "season", "crop_phase", "custom"),
    period = NULL,
    na_action = c("fail", "omit", "interpolate"),
    ...
) {
  rule <- match.arg(rule)
  comparison <- match.arg(comparison)
  time_unit <- match.arg(time_unit)
  na_action <- match.arg(na_action)

  # Validation and state assignment will be implemented next.
}
