#' Plot time-inhomogeneous transition probabilities
#'
#' Creates a faceted heatmap showing first-order transition probabilities
#' for each time period in a fitted inhomogeneous Markov-chain model.
#'
#' @importFrom rlang .data
#'
#' @param model An object of class `ms_inhomogeneous`.
#' @param ... Additional arguments passed to methods.
#'
#' @return A `ggplot` object.
#' @export
plot_inhomogeneous <- function(model, ...) {
  if (!inherits(model, "ms_inhomogeneous")) {
    stop(
      "`model` must be an object of class `ms_inhomogeneous`.",
      call. = FALSE
    )
  }

  plot_data <- do.call(
    rbind,
    lapply(
      names(model$transition_matrices),
      function(period_name) {
        matrix_data <- model$transition_matrices[[period_name]]$probabilities

        if (is.null(matrix_data)) {
          return(NULL)
        }

        period_data <- as.data.frame(as.table(matrix_data))

        names(period_data) <- c(
          "from_state",
          "to_state",
          "probability"
        )

        period_data$period <- period_name

        period_data
      }
    )
  )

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
      size = 3
    ) +
    ggplot2::scale_fill_gradient(
      low = "#f7fbff",
      high = "#08306b",
      name = "Transition\nprobability",
      na.value = "grey90"
    ) +
    ggplot2::facet_wrap(
      ~ period,
      scales = "fixed"
    ) +
    ggplot2::labs(
      title = "Time-inhomogeneous Markov-chain transitions",
      x = "To state",
      y = "From state"
    ) +
    ggplot2::theme_minimal(
      base_size = 11
    ) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(
        face = "bold"
      ),
      plot.title = ggplot2::element_text(
        face = "bold"
      )
    )
}
