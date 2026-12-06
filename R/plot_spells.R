#' Plot hydroclimatic spell durations
#'
#' Creates a box plot of spell durations for each hydroclimatic state,
#' optionally separated by a grouping variable such as district or station.
#'
#' @importFrom rlang .data
#'
#' @param spells An object of class `ms_spells`, usually created using
#'   `identify_spells()`.
#' @param ... Additional arguments passed to internal methods.
#'
#' @return A `ggplot` object showing the distribution of spell lengths.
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
#' spells <- identify_spells(states)
#'
#' plot_spells(spells)
plot_spells <- function(spells, ...) {
  if (!inherits(spells, "ms_spells")) {
    stop(
      "`spells` must be an object of class `ms_spells`.",
      call. = FALSE
    )
  }

  if (nrow(spells) == 0) {
    stop(
      "`spells` contains no spell records.",
      call. = FALSE
    )
  }

  if (
    !all(
      c(
        "group",
        "state",
        "spell_length"
      ) %in% names(spells)
    )
  ) {
    stop(
      "`spells` must contain the columns `group`, `state`, and `spell_length`.",
      call. = FALSE
    )
  }

  ggplot2::ggplot(
    spells,
    ggplot2::aes(
      x = .data$state,
      y = .data$spell_length,
      fill = .data$state
    )
  ) +
    ggplot2::geom_boxplot(
      colour = "grey25",
      linewidth = 0.5,
      outlier.colour = "firebrick",
      outlier.size = 2
    ) +
    ggplot2::geom_jitter(
      ggplot2::aes(
        colour = .data$state
      ),
      width = 0.15,
      alpha = 0.45,
      size = 1.5,
      show.legend = FALSE
    ) +
    ggplot2::facet_wrap(
      ~ group,
      scales = "free_y"
    ) +
    ggplot2::scale_fill_brewer(
      palette = "Set2",
      name = "State"
    ) +
    ggplot2::scale_colour_brewer(
      palette = "Set2",
      guide = "none"
    ) +
    ggplot2::labs(
      title = "Distribution of hydroclimatic spell durations",
      subtitle = "Each point represents one identified spell",
      x = "State",
      y = "Spell length"
    ) +
    ggplot2::theme_minimal(
      base_size = 12
    ) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(
        face = "bold"
      ),
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      legend.position = "bottom"
    )
}
