#' Identify hydroclimatic spells
#'
#' Identifies consecutive runs of the same state in a validated state
#' sequence. For example, it can identify dry spells, wet spells, or
#' sequences of crop-growth phases.
#'
#' @param states An object of class `ms_states`.
#' @param group Optional grouping variable, such as district or station.
#' @param ... Additional arguments passed to internal methods.
#'
#' @return An object of class `ms_spells` containing one row for every
#'   identified spell.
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
#' spells
identify_spells <- function(states, group = NULL, ...) {
  if (!inherits(states, "ms_states")) {
    stop(
      "`states` must be an object of class `ms_states`.",
      call. = FALSE
    )
  }

  state_values <- states$state
  date_values <- states$date

  if (is.null(state_values) || length(state_values) == 0) {
    stop(
      "`states` must contain at least one observation.",
      call. = FALSE
    )
  }

  if (anyNA(state_values)) {
    stop(
      "`states` contains missing state values.",
      call. = FALSE
    )
  }

  if (!is.null(group)) {
    if (!group %in% names(states)) {
      stop(
        "`group` must be an existing column name in `states`.",
        call. = FALSE
      )
    }

    group_values <- states[[group]]
  } else {
    group_values <- rep("all", length(state_values))
  }

  spell_id <- rep(NA_integer_, length(state_values))

  spell_counter <- 0

  for (i in seq_along(state_values)) {
    new_spell <- i == 1 ||
      state_values[i] != state_values[i - 1] ||
      group_values[i] != group_values[i - 1]

    if (new_spell) {
      spell_counter <- spell_counter + 1
    }

    spell_id[i] <- spell_counter
  }

  spell_data <- data.frame(
    group = group_values,
    state = state_values,
    date = date_values,
    spell_id = spell_id
  )

  spells <- stats::aggregate(
    date ~ group + state + spell_id,
    data = spell_data,
    FUN = function(x) {
      c(
        start_date = min(x),
        end_date = max(x),
        length = length(x)
      )
    }
  )

  spells <- do.call(
    data.frame,
    spells
  )

  names(spells) <- c(
    "group",
    "state",
    "spell_id",
    "start_date",
    "end_date",
    "spell_length"
  )

  spells$spell_id <- as.integer(spells$spell_id)
  spells$spell_length <- as.integer(spells$spell_length)

  spells$start_date <- as.Date(spells$start_date, origin = "1970-01-01")
  spells$end_date <- as.Date(spells$end_date, origin = "1970-01-01")

  structure(
    spells,
    class = c("ms_spells", class(spells))
  )
}
