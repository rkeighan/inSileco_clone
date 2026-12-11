#' Fit a logistic curve to the number of watersheds reached
#'
#' Fits `watersheds = asym / (1 + exp((xmid - year) / scal))` by nonlinear
#' least squares, using the self-starting [stats::SSlogis()] model so no
#' starting values are needed.
#'
#' The parameters are:
#' - `asym`: the number of watersheds eventually reached (the plateau);
#' - `xmid`: the year by which half of them were reached (fastest spread);
#' - `scal`: the time scale of spread, in years; the count goes from about
#'   27% to 73% of `asym` between `xmid - scal` and `xmid + scal`.
#'
#' @param spread A data frame with columns `year` and `watersheds`, as
#'   returned by [summarize_spread()].
#'
#' @return The fitted `nls` model. Use `coef()`, `summary()` or `predict()`
#'   on it.
#' @export
fit_spread <- function(spread) {
  stats::nls(watersheds ~ stats::SSlogis(year, asym, xmid, scal),
             data = spread)
}
