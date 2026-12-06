#' Fit a time-inhomogeneous Markov chain
#'
#' Estimates separate first-order transition-probability matrices for each
#' time period, such as week, month, season, crop phase, or custom period.
#'
#' @param states An object of class `ms_states`.
#' @param time_unit Temporal resolution used to define periods.
#' @param period Optional data frame defining custom periods or crop phases.
#'   It must contain the columns `start`, `end`, and `period`.
#' @param state_labels Optional character vector specifying the order and
#'   labels of states. If `NULL`, states are sorted alphabetically.
#' @param laplace Optional Laplace smoothing parameter. The default, 0,
#'   corresponds to maximum-likelihood estimation.
#' @param ... Additional arguments passed to internal methods.
#'
#' @return An object of class `ms_inhomogeneous` containing a separate
#'   transition-count matrix and transition-probability matrix for every
#'   time period.
#'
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
#' model <- fit_inhomogeneous(
#'   states,
#'   time_unit = "month"
#' )
#'
#' model
#'
#' transition_matrix(model, period = "2020-06")
fit_inhomogeneous <- function(
    states,
    time_unit = c(
      "week",
      "month",
      "season",
      "crop_phase",
      "custom"
    ),
    period = NULL,
    state_labels = NULL,
    laplace = 0,
    ...
) {
  time_unit <- match.arg(time_unit)

  if (!inherits(states, "ms_states")) {
    stop(
      "`states` must be an object of class `ms_states`.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(laplace) ||
    length(laplace) != 1 ||
    is.na(laplace) ||
    laplace < 0
  ) {
    stop(
      "`laplace` must be a single non-negative numeric value.",
      call. = FALSE
    )
  }

  if (
    time_unit %in% c("crop_phase", "custom") &&
    is.null(period)
  ) {
    stop(
      "For `time_unit = 'crop_phase'` or `'custom'`, supply a `period` table.",
      call. = FALSE
    )
  }

  state_values <- states$state
  date_values <- states$date

  if (is.null(state_values) || length(state_values) < 2) {
    stop(
      "`states` must contain at least two observations.",
      call. = FALSE
    )
  }

  if (anyNA(state_values)) {
    stop(
      "`states` contains missing state values.",
      call. = FALSE
    )
  }

  if (is.null(state_labels)) {
    state_labels <- sort(unique(state_values))
  }

  if (
    !is.character(state_labels) ||
    length(state_labels) < 2 ||
    anyDuplicated(state_labels) > 0
  ) {
    stop(
      "`state_labels` must be a character vector with at least two unique labels.",
      call. = FALSE
    )
  }

  observed_states <- unique(state_values)

  if (!all(observed_states %in% state_labels)) {
    stop(
      "Some observed states are not included in `state_labels`.",
      call. = FALSE
    )
  }

  if (time_unit == "week") {
    period_id <- paste0(
      "Week_",
      lubridate::isoweek(date_values)
    )
  }

  if (time_unit == "month") {
    period_id <- format(date_values, "%Y-%m")
  }

  if (time_unit == "season") {
    month <- as.integer(format(date_values, "%m"))

    period_id <- dplyr::case_when(
      month %in% c(12, 1, 2) ~ "winter",
      month %in% 3:5 ~ "summer",
      month %in% 6:9 ~ "monsoon",
      month %in% 10:11 ~ "post_monsoon"
    )
  }

  if (time_unit %in% c("crop_phase", "custom")) {
    period_id <- assign_custom_periods(
      date_values,
      period
    )
  }

  transition_data <- data.frame(
    period = period_id[-length(period_id)],
    from_state = state_values[-length(state_values)],
    to_state = state_values[-1]
  )

  period_names <- sort(unique(transition_data$period))

  transition_matrices <- vector(
    "list",
    length = length(period_names)
  )

  names(transition_matrices) <- period_names

  for (period_name in period_names) {
    subset_data <- transition_data[
      transition_data$period == period_name,
      ,
      drop = FALSE
    ]

    transition_counts <- matrix(
      0,
      nrow = length(state_labels),
      ncol = length(state_labels),
      dimnames = list(state_labels, state_labels)
    )

    if (nrow(subset_data) > 0) {
      for (i in seq_along(state_labels)) {
        for (j in seq_along(state_labels)) {
          transition_counts[i, j] <- sum(
            subset_data$from_state == state_labels[i] &
              subset_data$to_state == state_labels[j]
          )
        }
      }
    }

    smoothed_counts <- transition_counts + laplace

    row_totals <- rowSums(smoothed_counts)

    transition_probabilities <- matrix(
      NA_real_,
      nrow = nrow(smoothed_counts),
      ncol = ncol(smoothed_counts),
      dimnames = dimnames(smoothed_counts)
    )

    valid_rows <- row_totals > 0

    if (any(valid_rows)) {
      transition_probabilities[valid_rows, ] <- sweep(
        smoothed_counts[valid_rows, , drop = FALSE],
        1,
        row_totals[valid_rows],
        "/"
      )
    }

    transition_matrices[[period_name]] <- list(
      counts = transition_counts,
      probabilities = transition_probabilities,
      observations = nrow(subset_data)
    )
  }

  structure(
    list(
      states = states,
      time_unit = time_unit,
      period = period,
      state_labels = state_labels,
      laplace = laplace,
      transition_matrices = transition_matrices
    ),
    class = "ms_inhomogeneous"
  )
}
