#' Plot crop-phase transition probabilities
#'
#' Creates a faceted heatmap of first-order transition probabilities for
#' each crop phase in a fitted crop-phase Markov-chain model.
#'
#' @importFrom rlang .data
#'
#' @param model An object of class `ms_inhomogeneous`, fitted using
#'   `time_unit = "crop_phase"`.
#' @param ... Additional arguments passed to internal methods.
#'
#' @return A `ggplot` object showing crop-phase transition probabilities.
#'
#' @export
#'
#' @examples
#' set.seed(123)
#'
#' sample_rainfall <- data.frame(
#'   date = seq(
#'     as.Date("2020-06-15"),
#'     as.Date("2020-10-12"),
#'     by = "day"
#'   ),
#'   district = "Bankura",
#'   rainfall = pmax(
#'     0,
#'     rgamma(n = 120, shape = 0.8, scale = 12)
#'   ),
#'   aet = runif(n = 120, min = 2, max = 6)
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
#' rice_calendar <- define_crop_phases(
#'   crop = "rice",
#'   sowing_date = "2020-06-15",
#'   phases = c(
#'     "land_preparation",
#'     "transplanting",
#'     "vegetative",
#'     "reproductive",
#'     "maturity"
#'   ),
#'   durations = c(10, 15, 40, 35, 20)
#' )
#'
#' crop_model <- fit_inhomogeneous(
#'   states,
#'   time_unit = "crop_phase",
#'   period = rice_calendar
#' )
#'
#' plot_crop_phases(crop_model)
plot_crop_phases <- function(model, ...) {
  if (!inherits(model, "ms_inhomogeneous")) {
    stop(
      "`model` must be an object of class `ms_inhomogeneous`.",
      call. = FALSE
    )
  }

  if (model$time_unit != "crop_phase") {
    stop(
      "`model` must be fitted using `time_unit = 'crop_phase'`.",
      call. = FALSE
    )
  }

  plot_data <- do.call(
    rbind,
    lapply(
      names(model$transition_matrices),
      function(phase_name) {
        matrix_data <- model$transition_matrices[[phase_name]]$probabilities

        if (is.null(matrix_data)) {
          return(NULL)
        }

        phase_data <- as.data.frame(as.table(matrix_data))

        names(phase_data) <- c(
          "from_state",
          "to_state",
          "probability"
        )

        phase_data$phase <- phase_name

        phase_data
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
      ~ phase,
      scales = "fixed"
    ) +
    ggplot2::labs(
      title = "Crop-phase Markov-chain transition probabilities",
      subtitle = "Each panel shows transitions within one crop phase",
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
      ),
      plot.subtitle = ggplot2::element_text(
        colour = "grey30"
      )
    )
}
