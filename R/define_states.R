#' Define hydroclimatic states
#'
#' Converts a time-ordered data frame into a validated categorical state
#' sequence using a predefined state column, static threshold, dynamic
#' threshold, custom expression, quantiles, or multi-state rules.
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
#' @param expression Optional R expression returning state labels. The
#'   expression can refer directly to columns in `data`.
#' @param group Optional grouping variable, such as district or station.
#' @param time_unit Temporal resolution of the state sequence.
#' @param period Optional period table for crop phases or custom periods.
#' @param na_action Action for missing values.
#' @param ... Additional arguments passed to internal methods.
#'
#' @return An object of class `ms_states`.
#' @export
#'
#' @examples
#' set.seed(123)
#'
#' sample_rainfall <- data.frame(
#'   date = seq(
#'     as.Date("2020-06-01"),
#'     as.Date("2020-10-31"),
#'     by = "day"
#'   ),
#'   district = "Bankura",
#'   rainfall = pmax(
#'     0,
#'     rgamma(n = 153, shape = 0.8, scale = 12)
#'   ),
#'   aet = runif(n = 153, min = 2, max = 6)
#' )
#'
#' states <- define_states(
#'   data = sample_rainfall,
#'   date = "date",
#'   variable = "rainfall",
#'   dynamic_variable = "aet",
#'   rule = "dynamic_threshold",
#'   comparison = ">=",
#'   labels = c("dry", "wet"),
#'   group = "district",
#'   time_unit = "day"
#' )
#'
#' states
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

  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }

  if (!date %in% names(data)) {
    stop("`date` must be a column name in `data`.", call. = FALSE)
  }

  data[[date]] <- as.Date(data[[date]])

  if (rule == "predefined") {
    if (is.null(state)) {
      stop(
        "For `rule = 'predefined'`, supply the name of an existing state column.",
        call. = FALSE
      )
    }

    if (!state %in% names(data)) {
      stop(
        "`state` must be an existing column name in `data`.",
        call. = FALSE
      )
    }

    data$.state <- as.character(data[[state]])
  }

  if (rule == "static_threshold") {
    if (is.null(variable) || !variable %in% names(data)) {
      stop(
        "For `rule = 'static_threshold'`, `variable` must be an existing column name.",
        call. = FALSE
      )
    }

    if (is.null(threshold)) {
      stop(
        "For `rule = 'static_threshold'`, `threshold` must be supplied.",
        call. = FALSE
      )
    }

    if (is.null(labels) || length(labels) != 2) {
      stop(
        "For a static threshold, supply exactly two state labels.",
        call. = FALSE
      )
    }

    data$.state <- ifelse(
      data[[variable]] >= threshold,
      labels[2],
      labels[1]
    )
  }

  if (rule == "dynamic_threshold") {
    if (is.null(variable) || !variable %in% names(data)) {
      stop(
        "For `rule = 'dynamic_threshold'`, `variable` must be an existing column name.",
        call. = FALSE
      )
    }

    if (
      is.null(dynamic_variable) ||
      !dynamic_variable %in% names(data)
    ) {
      stop(
        "For `rule = 'dynamic_threshold'`, `dynamic_variable` must be an existing column name.",
        call. = FALSE
      )
    }

    if (is.null(labels) || length(labels) != 2) {
      stop(
        "For a dynamic threshold, supply exactly two state labels.",
        call. = FALSE
      )
    }

    data$.state <- switch(
      comparison,
      ">" = ifelse(
        data[[variable]] > data[[dynamic_variable]],
        labels[2],
        labels[1]
      ),
      ">=" = ifelse(
        data[[variable]] >= data[[dynamic_variable]],
        labels[2],
        labels[1]
      ),
      "<" = ifelse(
        data[[variable]] < data[[dynamic_variable]],
        labels[2],
        labels[1]
      ),
      "<=" = ifelse(
        data[[variable]] <= data[[dynamic_variable]],
        labels[2],
        labels[1]
      ),
      "==" = ifelse(
        data[[variable]] == data[[dynamic_variable]],
        labels[2],
        labels[1]
      )
    )
  }

  if (rule == "custom_expression") {
    if (is.null(expression)) {
      stop(
        "For `rule = 'custom_expression'`, supply an `expression`.",
        call. = FALSE
      )
    }

    expression <- rlang::enquo(expression)

    data$.state <- rlang::eval_tidy(
      expression,
      data = data
    )
  }

  if (rule == "quantile") {
    if (is.null(variable) || !variable %in% names(data)) {
      stop(
        "For `rule = 'quantile'`, `variable` must be an existing column name.",
        call. = FALSE
      )
    }

    if (is.null(breaks)) {
      stop(
        "For `rule = 'quantile'`, supply probability `breaks`.",
        call. = FALSE
      )
    }

    if (is.null(labels)) {
      stop(
        "For `rule = 'quantile'`, supply state `labels`.",
        call. = FALSE
      )
    }

    data$.state <- cut(
      data[[variable]],
      breaks = stats::quantile(
        data[[variable]],
        probs = breaks,
        na.rm = TRUE
      ),
      labels = labels,
      include.lowest = TRUE
    )
  }

  if (rule == "multi_state") {
    if (is.null(variable) || !variable %in% names(data)) {
      stop(
        "For `rule = 'multi_state'`, `variable` must be an existing column name.",
        call. = FALSE
      )
    }

    if (is.null(breaks)) {
      stop(
        "For `rule = 'multi_state'`, supply `breaks`.",
        call. = FALSE
      )
    }

    if (is.null(labels)) {
      stop(
        "For `rule = 'multi_state'`, supply state `labels`.",
        call. = FALSE
      )
    }

    data$.state <- cut(
      data[[variable]],
      breaks = breaks,
      labels = labels,
      include.lowest = TRUE
    )
  }

  if (na_action == "fail" && anyNA(data$.state)) {
    stop(
      "Missing states are not allowed when `na_action = 'fail'`.",
      call. = FALSE
    )
  }

  if (na_action == "omit") {
    data <- data[!is.na(data$.state), , drop = FALSE]
  }

  if (nrow(data) == 0) {
    stop("No valid observations remain after handling missing values.",
         call. = FALSE)
  }

  names(data)[names(data) == ".state"] <- "state"

  data$state <- as.character(data$state)

  if (!is.null(group)) {
    if (!group %in% names(data)) {
      stop(
        "`group` must be an existing column name in `data`.",
        call. = FALSE
      )
    }
  }

  structure(
    data,
    class = c("ms_states", class(data))
  )
}
