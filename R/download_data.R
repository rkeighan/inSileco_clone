#' Download a data file
#'
#' Downloads the file at `url` and saves it, unchanged, at `path`. Creates
#' the folder of `path` when it is missing.
#'
#' @param url The URL of the file to download.
#' @param path The path, relative to the project root, where the file is
#'   saved.
#'
#' @return `path`, invisibly.
#' @export
download_data <- function(url, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::download.file(url, destfile = path, mode = "wb")
  invisible(path)
}
