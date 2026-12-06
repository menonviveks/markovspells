#' Extract a transition-probability matrix
#'
#' @param model An object of class `ms_markov`.
#' @param ... Additional arguments passed to methods.
#'
#' @return A transition-probability matrix.
#' @export
transition_matrix <- function(model, ...) {
  if (!inherits(model, "ms_markov")) {
    stop("`model` must be an object of class `ms_markov`.", call. = FALSE)
  }

  model$transition_probabilities
}
