#' Summarise a homogeneous Markov-chain model
#'
#' @param object An object of class `ms_markov`.
#' @param ... Additional arguments passed to methods.
#'
#' @return A list containing model summary information.
#'
#' @export
summary.ms_markov <- function(object, ...) {
  transition_counts <- object$transition_counts

  total_transitions <- sum(transition_counts)

  out <- list(
    model_type = object$type,
    order = object$order,
    state_labels = object$state_labels,
    n_states = length(object$state_labels),
    total_transitions = total_transitions,
    transition_counts = transition_counts,
    transition_probabilities = object$transition_probabilities,
    laplace = object$laplace
  )

  class(out) <- "summary.ms_markov"

  out
}

#' Print a homogeneous Markov-chain model summary
#'
#' @param x An object of class `summary.ms_markov`.
#' @param ... Additional arguments passed to methods.
#'
#' @return The input object, invisibly.
#'
#' @export
print.summary.ms_markov <- function(x, ...) {
  cat("Summary of homogeneous Markov-chain model\n")
  cat("-----------------------------------------\n")
  cat("Model type:", x$model_type, "\n")
  cat("Order:", x$order, "\n")
  cat("Number of states:", x$n_states, "\n")
  cat("Total transitions:", x$total_transitions, "\n")
  cat("Laplace smoothing:", x$laplace, "\n\n")

  cat("Transition counts:\n")
  print(x$transition_counts)

  cat("\nTransition probabilities:\n")
  print(round(x$transition_probabilities, 3))

  invisible(x)
}

#' Summarise a time-inhomogeneous Markov-chain model
#'
#' @param object An object of class `ms_inhomogeneous`.
#' @param ... Additional arguments passed to methods.
#'
#' @return A list containing model summary information.
#'
#' @export
summary.ms_inhomogeneous <- function(object, ...) {
  period_names <- names(object$transition_matrices)

  observations <- vapply(
    object$transition_matrices,
    function(x) x$observations,
    numeric(1)
  )

  out <- list(
    time_unit = object$time_unit,
    state_labels = object$state_labels,
    n_states = length(object$state_labels),
    n_periods = length(period_names),
    period_names = period_names,
    observations = observations,
    laplace = object$laplace
  )

  class(out) <- "summary.ms_inhomogeneous"

  out
}

#' Print a time-inhomogeneous Markov-chain model summary
#'
#' @param x An object of class `summary.ms_inhomogeneous`.
#' @param ... Additional arguments passed to methods.
#'
#' @return The input object, invisibly.
#'
#' @export
print.summary.ms_inhomogeneous <- function(x, ...) {
  cat("Summary of time-inhomogeneous Markov-chain model\n")
  cat("-------------------------------------------------\n")
  cat("Time unit:", x$time_unit, "\n")
  cat("Number of states:", x$n_states, "\n")
  cat("Number of periods:", x$n_periods, "\n")
  cat("Laplace smoothing:", x$laplace, "\n\n")

  period_table <- data.frame(
    period = x$period_names,
    observations = as.integer(x$observations)
  )

  print(period_table, row.names = FALSE)

  invisible(x)
}
