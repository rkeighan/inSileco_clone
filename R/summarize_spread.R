#' Count the watersheds reached by the end of each year
#'
#' Finds the first year each watershed has a record, then counts how many
#' watersheds had been reached by the end of each year. Every year from the
#' first to the last record year is returned, including years in which no new
#' watershed was reached, because the cumulative count is defined for those
#' years too.
#'
#' Records with no watershed or no year are left out, with a message giving
#' how many.
#'
#' @param occurrences A data frame of cleaned occurrences, as returned by
#'   [clean_occurrences()], with a `year` column and the column named by
#'   `watershed`.
#' @param watershed Name of the column identifying the watershed, such as
#'   `"huc8"` (the default), `"huc10"` or `"huc12"`.
#'
#' @return A tibble with one row per year and columns `year`,
#'   `new_watersheds` (watersheds first reached that year) and `watersheds`
#'   (watersheds reached by the end of that year).
#' @export
summarize_spread <- function(occurrences, watershed = "huc8") {
  stopifnot(watershed %in% names(occurrences))

  ws <- occurrences[[watershed]]
  year <- occurrences$year
  missing <- is.na(ws) | is.na(year)
  if (any(missing)) {
    message(sum(missing), " records with no ", watershed,
            " or no year were left out.")
  }
  ws <- ws[!missing]
  year <- year[!missing]

  first_year <- tapply(year, ws, min)
  years <- seq(min(year), max(year))
  new_watersheds <- as.integer(table(factor(first_year, levels = years)))

  dplyr::tibble(
    year = years,
    new_watersheds = new_watersheds,
    watersheds = cumsum(new_watersheds)
  )
}
