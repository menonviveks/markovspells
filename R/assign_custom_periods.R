#' Assign observations to custom or crop-phase periods
#'
#' @param dates A vector of dates.
#' @param period A data frame with columns `start`, `end`, and either
#'   `period` or `phase`.
#'
#' @return A character vector assigning each date to a period.
#'
#' @keywords internal
assign_custom_periods <- function(dates, period) {
  if (
    !is.data.frame(period) ||
    !all(c("start", "end") %in% names(period))
  ) {
    stop(
      "`period` must be a data frame with columns `start` and `end`.",
      call. = FALSE
    )
  }

  if (
    !"period" %in% names(period) &&
    !"phase" %in% names(period)
  ) {
    stop(
      "`period` must contain either a `period` or `phase` column.",
      call. = FALSE
    )
  }

  if ("phase" %in% names(period)) {
    period$period <- as.character(period$phase)
  }

  period$start <- as.Date(period$start)
  period$end <- as.Date(period$end)

  assigned <- rep(NA_character_, length(dates))

  for (i in seq_len(nrow(period))) {
    assigned[
      dates >= period$start[i] &
        dates <= period$end[i]
    ] <- period$period[i]
  }

  if (anyNA(assigned)) {
    stop(
      "Some dates are not covered by the supplied `period` table.",
      call. = FALSE
    )
  }

  assigned
}
