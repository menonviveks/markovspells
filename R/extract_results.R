#' Extract a transition-probability matrix
#'
#' Extracts the transition-probability matrix from a fitted homogeneous or
#' time-inhomogeneous Markov-chain model.
#'
#' @param model An object of class `ms_markov` or `ms_inhomogeneous`.
#' @param period Optional period name. Required for an inhomogeneous model.
#' @param ... Additional arguments passed to methods.
#'
#' @return A transition-probability matrix.
#' @export
transition_matrix <- function(model, period = NULL, ...) {
  if (!inherits(model, c("ms_markov", "ms_inhomogeneous"))) {
    stop(
      "`model` must be an object of class 'ms_markov' or 'ms_inhomogeneous'.",
      call. = FALSE
    )
  }

  UseMethod("transition_matrix", model)
}

#' @rdname transition_matrix
#' @export
transition_matrix.ms_markov <- function(model, period = NULL, ...) {
  if (!is.null(period)) {
    warning(
      "`period` is ignored for homogeneous Markov-chain models.",
      call. = FALSE
    )
  }

  model$transition_probabilities
}

#' @rdname transition_matrix
#' @export
transition_matrix.ms_inhomogeneous <- function(
    model,
    period = NULL,
    ...
) {
  if (is.null(period)) {
    stop(
      "For an inhomogeneous model, supply the name of a period.",
      call. = FALSE
    )
  }

  if (!period %in% names(model$transition_matrices)) {
    stop(
      "`period` is not available in the fitted model.",
      call. = FALSE
    )
  }

  model$transition_matrices[[period]]$probabilities
}
