#' Fit a homogeneous Markov chain
#'
#' Estimates transition probabilities for a homogeneous Markov chain of
#' specified order from a validated state sequence.
#'
#' @param states An object of class `ms_states`.
#' @param order Markov-chain order. Currently, only order 1 is implemented.
#' @param state_labels Optional character vector of state labels.
#' @param laplace Optional Laplace smoothing parameter. The default, 0,
#'   corresponds to maximum-likelihood estimation.
#' @param ... Additional arguments passed to internal methods.
#' @return An object of class `ms_markov`.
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
#' model <- fit_homogeneous(states, order = 1)
#'
#' model
fit_homogeneous <- function(
    states,
    order = 1,
    state_labels = NULL,
    laplace = 0,
    ...
) {
  if (!inherits(states, "ms_states")) {
    stop("`states` must be an object of class `ms_states`.", call. = FALSE)
  }

  if (
    !is.numeric(order) ||
    length(order) != 1 ||
    order < 1 ||
    order != floor(order)
  ) {
    stop("`order` must be a positive integer.", call. = FALSE)
  }

  if (order != 1) {
    stop(
      "Only first-order homogeneous Markov chains are implemented in v0.0.1.",
      call. = FALSE
    )
  }

  if (!is.numeric(laplace) || length(laplace) != 1 || laplace < 0) {
    stop("`laplace` must be a non-negative numeric value.", call. = FALSE)
  }

  state_values <- states$state

  if (is.null(state_labels)) {
    state_labels <- sort(unique(state_values))
  }

  if (length(state_labels) < 2) {
    stop(
      "At least two unique states are required to fit a Markov chain.",
      call. = FALSE
    )
  }

  n_states <- length(state_labels)

  transition_counts <- matrix(
    0,
    nrow = n_states,
    ncol = n_states,
    dimnames = list(state_labels, state_labels)
  )

  from_state <- state_values[-length(state_values)]
  to_state <- state_values[-1]

  for (i in seq_len(n_states)) {
    for (j in seq_len(n_states)) {
      transition_counts[i, j] <- sum(
        from_state == state_labels[i] &
          to_state == state_labels[j]
      )
    }
  }

  smoothed_counts <- transition_counts + laplace

  row_totals <- rowSums(smoothed_counts)

  if (any(row_totals == 0)) {
    stop(
      "At least one state has no observed transitions. Increase `laplace` or provide more data.",
      call. = FALSE
    )
  }

  transition_probabilities <- sweep(
    smoothed_counts,
    1,
    row_totals,
    "/"
  )

  structure(
    list(
      states = states,
      order = order,
      type = "homogeneous",
      state_labels = state_labels,
      transition_counts = transition_counts,
      transition_probabilities = transition_probabilities,
      laplace = laplace
    ),
    class = "ms_markov"
  )
}
