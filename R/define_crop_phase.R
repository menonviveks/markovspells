#' Define a crop-phase calendar
#'
#' Creates a crop-phase calendar from a sowing date, crop name, phase names,
#' and phase durations. The resulting table can be supplied to
#' `fit_inhomogeneous()` using `time_unit = "crop_phase"`.
#'
#' @param crop Character string giving the crop name, such as `"rice"`.
#' @param sowing_date Sowing or planting date. It can be a `Date` or a
#'   character string in `"YYYY-MM-DD"` format.
#' @param phases Character vector of crop-phase names.
#' @param durations Numeric vector of phase durations in days. It must have
#'   the same length as `phases`.
#' @param ... Additional arguments passed to internal methods.
#'
#' @return A data frame of class `ms_crop_calendar` with columns `crop`,
#'   `phase`, `start`, `end`, and `duration`.
#'
#' @export
#'
#' @examples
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
#' rice_calendar
define_crop_phases <- function(
    crop,
    sowing_date,
    phases,
    durations,
    ...
) {
  if (!is.character(crop) || length(crop) != 1 || is.na(crop)) {
    stop(
      "`crop` must be a single non-missing character value.",
      call. = FALSE
    )
  }

  if (
    !is.character(sowing_date) &&
    !inherits(sowing_date, "Date")
  ) {
    stop(
      "`sowing_date` must be a Date or a character string in YYYY-MM-DD format.",
      call. = FALSE
    )
  }

  if (is.character(sowing_date)) {
    sowing_date <- as.Date(sowing_date)
  }

  if (is.na(sowing_date)) {
    stop(
      "`sowing_date` could not be interpreted as a valid date.",
      call. = FALSE
    )
  }

  if (
    !is.character(phases) ||
    length(phases) < 1 ||
    anyNA(phases) ||
    anyDuplicated(phases) > 0
  ) {
    stop(
      "`phases` must be a character vector with unique, non-missing phase names.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(durations) ||
    length(durations) != length(phases) ||
    anyNA(durations) ||
    any(durations <= 0) ||
    any(durations != floor(durations))
  ) {
    stop(
      "`durations` must be a positive integer vector with the same length as `phases`.",
      call. = FALSE
    )
  }

  start_date <- sowing_date

  crop_calendar <- data.frame(
    crop = character(),
    phase = character(),
    start = as.Date(character()),
    end = as.Date(character()),
    duration = integer()
  )

  for (i in seq_along(phases)) {
    end_date <- start_date + durations[i] - 1

    crop_calendar <- rbind(
      crop_calendar,
      data.frame(
        crop = crop,
        phase = phases[i],
        start = start_date,
        end = end_date,
        duration = as.integer(durations[i])
      )
    )

    start_date <- end_date + 1
  }

  structure(
    crop_calendar,
    class = c("ms_crop_calendar", class(crop_calendar))
  )
}
