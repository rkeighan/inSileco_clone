#' Clean the occurrence records
#'
#' Reads the raw occurrence file and applies four cleaning rules, in order:
#'
#' 1. Dates: `date` becomes a real `Date` when the raw value is a complete,
#'    valid calendar date no later than `max_date`, and `NA` otherwise.
#'    `year` and `month` are added from the raw value, so records with only a
#'    year (or a year and month) keep them. No rows are dropped by this step.
#' 2. Provinces: codes in `state` are replaced by full names using
#'    `provinces`.
#' 3. Removed populations: records whose `status` is in `exclude_status`, or
#'    whose `comments` match `exclude_comments`, are dropped.
#' 4. Duplicates: records with the same values in `dup_cols` (by default the
#'    same latitude, longitude and date) are dropped, keeping the first.
#'
#' Every column is read as text so codes such as `huc8` keep their leading
#' zeros. The number of rows after each step is reported with `message()`.
#'
#' @param path Path, relative to the project root, of the raw occurrence CSV.
#' @param provinces Named character vector: names are the codes found in
#'   `state`, values the full names that replace them.
#' @param exclude_status Values of `status` whose records are dropped.
#' @param exclude_comments Regular expression (case ignored) matched against
#'   `comments`; matching records are dropped. `NULL` to skip.
#' @param max_date Latest date accepted as real; later dates become `NA`.
#' @param dup_cols Columns that together define a duplicate. `year` and
#'   `month` are included with `date` so records with incomplete dates (where
#'   `date` is `NA`) are only duplicates when their year and month also match.
#'
#' @return A tibble of the cleaned records, with `date` as a `Date` and new
#'   integer columns `year` and `month`.
#' @export
clean_occurrences <- function(path,
                              provinces = c(QC = "Quebec", ON = "Ontario",
                                            ONT = "Ontario"),
                              exclude_status = c("failed", "eradicated",
                                                 "extirpated"),
                              exclude_comments = "eradicat|extirpat|remove all",
                              max_date = Sys.Date(),
                              dup_cols = c("decimalLatitude",
                                           "decimalLongitude",
                                           "date", "year", "month")) {
  occ <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character())
  )
  message("Read ", nrow(occ), " rows from ", path)

  # 1. Dates -----------------------------------------------------------------
  raw <- occ$date
  well_formed <- grepl("^\\d{4}(-\\d{1,2}){0,2}$", raw)
  pieces <- strsplit(ifelse(well_formed, raw, NA_character_), "-",
                     fixed = TRUE)
  year <- as.integer(vapply(pieces, `[`, character(1), 1))
  month <- as.integer(vapply(pieces, `[`, character(1), 2))
  day <- as.integer(vapply(pieces, `[`, character(1), 3))

  bad_month <- !is.na(month) & (month < 1 | month > 12)
  month[bad_month] <- NA
  max_year <- as.integer(format(max_date, "%Y"))
  future_year <- !is.na(year) & year > max_year
  year[future_year] <- NA
  month[future_year] <- NA

  date <- as.Date(
    ifelse(!is.na(year) & !is.na(month) & !is.na(day),
           sprintf("%04d-%02d-%02d", year, month, day), NA_character_),
    format = "%Y-%m-%d"
  )
  future_date <- !is.na(date) & date > max_date
  date[future_date] <- NA

  future <- future_year | future_date
  not_real <- !future & (bad_month | (!is.na(day) & is.na(date)))
  occ$date <- date
  occ$year <- year
  occ$month <- month
  message(
    "Dates: ", sum(!is.na(date)), " complete, ",
    sum(is.na(date) & !is.na(month)), " year-month only, ",
    sum(is.na(month) & !is.na(year)), " year only, ",
    sum(is.na(year)), " without a usable year (",
    sum(!well_formed & !is.na(raw)), " malformed, ",
    sum(not_real), " with an impossible month or day, ",
    sum(future), " in the future). Rows: ", nrow(occ)
  )

  # 2. Provinces -------------------------------------------------------------
  is_code <- occ$state %in% names(provinces)
  occ$state[is_code] <- unname(provinces[occ$state[is_code]])
  message("Provinces: ", sum(is_code), " codes replaced by full names. ",
          sum(is.na(occ$state)), " rows have no state. Rows: ", nrow(occ))

  # 3. Removed populations ---------------------------------------------------
  by_status <- occ$status %in% exclude_status
  by_comment <- if (is.null(exclude_comments)) {
    rep(FALSE, nrow(occ))
  } else {
    grepl(exclude_comments, occ$comments, ignore.case = TRUE)
  }
  excluded <- by_status | by_comment
  message("Removed populations: ", sum(by_status), " rows by status, ",
          sum(by_comment), " by comment (keys: ",
          paste(occ$key[excluded], collapse = ", "), ") dropped. Rows: ",
          nrow(occ) - sum(excluded))
  occ <- occ[!excluded, ]

  # 4. Duplicates ------------------------------------------------------------
  dup <- duplicated(occ[dup_cols])
  occ <- occ[!dup, ]
  message("Duplicates: ", sum(dup), " rows dropped. Rows: ", nrow(occ))

  occ
}
