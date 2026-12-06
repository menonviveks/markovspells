#' Print a homogeneous Markov-chain model
#'
#' Prints a concise summary of a fitted homogeneous Markov-chain model,
#' including its order, states, smoothing parameter, and transition-probability
#' matrix.
#'
#' @param x An object of class `ms_markov`.
#' @param ... Additional arguments passed to methods.
#'
#' @return The input object, invisibly.
#'
#' @export
print.ms_markov <- function(x, ...) {
  cat("Homogeneous Markov-chain model\n")
  cat("------------------------------\n")
  cat("Order:", x$order, "\n")
  cat("States:", paste(x$state_labels, collapse = ", "), "\n")
  cat("Laplace smoothing:", x$laplace, "\n\n")

  cat("Transition probabilities:\n")
  print(round(x$transition_probabilities, 3))

  invisible(x)
}

#' Print a time-inhomogeneous Markov-chain model
#'
#' Prints a concise summary of a fitted time-inhomogeneous Markov-chain model,
#' including its time unit, states, number of periods, and available period
#' names.
#'
#' @param x An object of class `ms_inhomogeneous`.
#' @param ... Additional arguments passed to methods.
#'
#' @return The input object, invisibly.
#'
#' @export
print.ms_inhomogeneous <- function(x, ...) {
  cat("Time-inhomogeneous Markov-chain model\n")
  cat("--------------------------------------\n")
  cat("Time unit:", x$time_unit, "\n")
  cat("States:", paste(x$state_labels, collapse = ", "), "\n")
  cat("Number of periods:", length(x$transition_matrices), "\n")
  cat("Laplace smoothing:", x$laplace, "\n\n")

  cat("Available periods:\n")
  print(names(x$transition_matrices))

  invisible(x)
}

#' Print identified spells
#'
#' Prints a concise table of identified hydroclimatic spells, including the
#' grouping variable, state, start date, end date, and spell duration.
#'
#' @param x An object of class `ms_spells`.
#' @param ... Additional arguments passed to methods.
#'
#' @return The input object, invisibly.
#'
#' @export
print.ms_spells <- function(x, ...) {
  cat("Hydroclimatic spells\n")
  cat("--------------------\n")
  cat("Number of spells:", nrow(x), "\n")
  cat(
    "States:",
    paste(sort(unique(x$state)), collapse = ", "),
    "\n\n"
  )

  spell_table <- x[
    ,
    c(
      "group",
      "state",
      "start_date",
      "end_date",
      "spell_length"
    ),
    drop = FALSE
  ]

  class(spell_table) <- setdiff(
    class(spell_table),
    "ms_spells"
  )

  print(
    spell_table,
    row.names = FALSE
  )

  invisible(x)
}

#' Print model comparison results
#'
#' Prints a comparison of homogeneous and time-inhomogeneous Markov-chain
#' models, including log-likelihood, number of parameters, AIC, BIC, and the
#' preferred model based on AIC.
#'
#' @param x An object of class `ms_model_comparison`.
#' @param ... Additional arguments passed to methods.
#'
#' @return The input object, invisibly.
#'
#' @export
print.ms_model_comparison <- function(x, ...) {
  cat("Markov-model comparison\n")
  cat("-----------------------\n")

  comparison_table <- x

  class(comparison_table) <- setdiff(
    class(comparison_table),
    "ms_model_comparison"
  )

  print(
    comparison_table,
    row.names = FALSE
  )

  preferred_model <- x$model[x$preferred == "yes"]

  cat(
    "\nPreferred model based on AIC:",
    paste(preferred_model, collapse = ", "),
    "\n"
  )

  invisible(x)
}
