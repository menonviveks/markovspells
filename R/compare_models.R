#' Compare homogeneous and inhomogeneous Markov models
#'
#' Compares a fitted homogeneous Markov-chain model with a fitted
#' time-inhomogeneous Markov-chain model using log-likelihood, Akaike
#' Information Criterion (AIC), and Bayesian Information Criterion (BIC).
#'
#' @param homogeneous_model An object of class `ms_markov`.
#' @param inhomogeneous_model An object of class `ms_inhomogeneous`.
#' @param ... Additional arguments passed to internal methods.
#'
#' @return A data frame of class `ms_model_comparison` containing
#'   log-likelihood, AIC, BIC, number of parameters, number of observations,
#'   and the preferred model.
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
#' homogeneous_model <- fit_homogeneous(states, order = 1)
#'
#' inhomogeneous_model <- fit_inhomogeneous(
#'   states,
#'   time_unit = "month"
#' )
#'
#' compare_models(
#'   homogeneous_model,
#'   inhomogeneous_model
#' )
compare_models <- function(
    homogeneous_model,
    inhomogeneous_model,
    ...
) {
  if (!inherits(homogeneous_model, "ms_markov")) {
    stop(
      "`homogeneous_model` must be an object of class `ms_markov`.",
      call. = FALSE
    )
  }

  if (!inherits(inhomogeneous_model, "ms_inhomogeneous")) {
    stop(
      "`inhomogeneous_model` must be an object of class `ms_inhomogeneous`.",
      call. = FALSE
    )
  }

  state_values <- homogeneous_model$states$state

  n_observations <- length(state_values) - 1

  state_labels <- homogeneous_model$state_labels

  n_states <- length(state_labels)

  homogeneous_log_likelihood <- calculate_log_likelihood(
    state_values[-1],
    homogeneous_model$transition_probabilities,
    from_states = state_values[-length(state_values)]
  )

  inhomogeneous_log_likelihood <- 0

  period_names <- names(inhomogeneous_model$transition_matrices)

  transition_data <- data.frame(
    from_state = state_values[-length(state_values)],
    to_state = state_values[-1]
  )

  transition_data$period <- assign_model_periods(
    inhomogeneous_model,
    state_values
  )

  for (period_name in period_names) {
    subset_data <- transition_data[
      transition_data$period == period_name,
      ,
      drop = FALSE
    ]

    if (nrow(subset_data) == 0) {
      next
    }

    period_matrix <- inhomogeneous_model$transition_matrices[[
      period_name
    ]]$probabilities

    inhomogeneous_log_likelihood <- inhomogeneous_log_likelihood +
      calculate_log_likelihood(
        subset_data$to_state,
        period_matrix,
        from_states = subset_data$from_state
      )
  }

  homogeneous_parameters <- n_states * (n_states - 1)

  inhomogeneous_parameters <- length(period_names) *
    n_states *
    (n_states - 1)

  homogeneous_aic <- -2 * homogeneous_log_likelihood +
    2 * homogeneous_parameters

  homogeneous_bic <- -2 * homogeneous_log_likelihood +
    log(n_observations) * homogeneous_parameters

  inhomogeneous_aic <- -2 * inhomogeneous_log_likelihood +
    2 * inhomogeneous_parameters

  inhomogeneous_bic <- -2 * inhomogeneous_log_likelihood +
    log(n_observations) * inhomogeneous_parameters

  comparison <- data.frame(
    model = c(
      "homogeneous",
      "inhomogeneous"
    ),
    log_likelihood = c(
      homogeneous_log_likelihood,
      inhomogeneous_log_likelihood
    ),
    n_parameters = c(
      homogeneous_parameters,
      inhomogeneous_parameters
    ),
    n_observations = rep(
      n_observations,
      2
    ),
    AIC = c(
      homogeneous_aic,
      inhomogeneous_aic
    ),
    BIC = c(
      homogeneous_bic,
      inhomogeneous_bic
    )
  )

  comparison$preferred <- ifelse(
    comparison$AIC == min(comparison$AIC),
    "yes",
    "no"
  )

  structure(
    comparison,
    class = c(
      "ms_model_comparison",
      class(comparison)
    )
  )
}
