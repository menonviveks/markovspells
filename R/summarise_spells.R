#' Summarise hydroclimatic spells
#'
#' Calculates summary statistics for identified hydroclimatic spells,
#' including the number of spells, mean duration, median duration, minimum
#' duration, maximum duration, total duration, and proportion of observations.
#'
#' @param spells An object of class `ms_spells`, usually created using
#'   `identify_spells()`.
#' @param total_observations Optional total number of observations. If `NULL`,
#'   the total is estimated from the sum of spell lengths.
#' @param ... Additional arguments passed to internal methods.
#'
#' @return A data frame of class `ms_spell_summary` containing spell summary
#'   statistics for every state and group.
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
#' summarise_spells(spells)
summarise_spells <- function(
    spells,
    total_observations = NULL,
    ...
) {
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

  if (is.null(total_observations)) {
    total_observations <- sum(spells$spell_length)
  }

  if (
    !is.numeric(total_observations) ||
    length(total_observations) != 1 ||
    is.na(total_observations) ||
    total_observations <= 0
  ) {
    stop(
      "`total_observations` must be a positive numeric value.",
      call. = FALSE
    )
  }

  summary_data <- stats::aggregate(
    spell_length ~ group + state,
    data = spells,
    FUN = function(x) {
      c(
        n_spells = length(x),
        mean_length = mean(x),
        median_length = stats::median(x),
        min_length = min(x),
        max_length = max(x),
        total_length = sum(x)
      )
    }
  )

  summary_data <- do.call(
    data.frame,
    summary_data
  )

  names(summary_data) <- c(
    "group",
    "state",
    "n_spells",
    "mean_spell_length",
    "median_spell_length",
    "min_spell_length",
    "max_spell_length",
    "total_spell_length"
  )

  summary_data$n_spells <- as.integer(summary_data$n_spells)
  summary_data$mean_spell_length <- as.numeric(
    summary_data$mean_spell_length
  )
  summary_data$median_spell_length <- as.numeric(
    summary_data$median_spell_length
  )
  summary_data$min_spell_length <- as.integer(
    summary_data$min_spell_length
  )
  summary_data$max_spell_length <- as.integer(
    summary_data$max_spell_length
  )
  summary_data$total_spell_length <- as.integer(
    summary_data$total_spell_length
  )

  summary_data$proportion <- summary_data$total_spell_length /
    total_observations

  structure(
    summary_data,
    class = c("ms_spell_summary", class(summary_data))
  )
}
