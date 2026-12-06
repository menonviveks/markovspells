#' Plot a transition-probability matrix
#'
#' Creates a heatmap of estimated transition probabilities from a fitted
#' homogeneous Markov-chain model.
#' @importFrom rlang .data
#' @param model An object of class `ms_markov`.
#' @param ... Additional arguments passed to methods.
#'
#' @return A `ggplot` object showing transition probabilities.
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
#' plot_transitions(model)
plot_transitions <- function(model, ...) {
  if (!inherits(model, "ms_markov")) {
    stop("`model` must be an object of class `ms_markov`.", call. = FALSE)
  }

  transition_matrix <- model$transition_probabilities

  plot_data <- as.data.frame(as.table(transition_matrix))

  names(plot_data) <- c("from_state", "to_state", "probability")

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = .data$to_state,
      y = .data$from_state,
      fill = .data$probability
    )
  ) +
    ggplot2::geom_tile(
      colour = "white",
      linewidth = 1
    ) +
    ggplot2::geom_text(
      ggplot2::aes(
        label = sprintf("%.2f", .data$probability)
      ),
      colour = "black",
      size = 4
    ) +
    ggplot2::scale_fill_gradient(
      low = "#f7fbff",
      high = "#08306b",
      name = "Transition\nprobability"
    ) +
    ggplot2::labs(
      title = "Homogeneous Markov-chain transition probabilities",
      x = "To state",
      y = "From state"
    ) +
    ggplot2::theme_minimal(
      base_size = 12
    ) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.title = ggplot2::element_text(
        face = "bold"
      ),
      plot.title = ggplot2::element_text(
        face = "bold"
      )
    )
}
