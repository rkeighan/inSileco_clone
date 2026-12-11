#' Count records by year, status and record type
#'
#' Counts the cleaned occurrence records in each combination of year, status
#' and record type. Records with no status are kept as their own group, with
#' `status` missing (`NA`). Only combinations that occur in the data are
#' returned, so years without records are absent (no rows with 0).
#'
#' @param occurrences A data frame of cleaned occurrences, as returned by
#'   [clean_occurrences()], with columns `year`, `status` and `recordType`.
#'
#' @return A tibble with columns `year`, `status`, `record_type` and
#'   `records`, sorted by year, status and record type.
#' @export
summarize_records <- function(occurrences) {
  dplyr::count(occurrences, year, status, record_type = recordType,
               name = "records")
}
