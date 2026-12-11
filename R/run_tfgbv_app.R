#' Launch the point-and-click TFGBV app
#'
#' Starts a local Shiny application that wraps the package pipeline: choose a
#' survey preset, point at a DHS women's recode on your own disk (or use the
#' bundled synthetic data), harmonize to the shared domains, fit latent class
#' models over a range of class counts, and view the fit statistics and class
#' profiles. The app runs entirely on your machine; no data are uploaded.
#'
#' @param launch.browser Logical; open in the system browser (default
#'   \code{TRUE}).
#' @param ... Passed to \code{shiny::runApp}.
#'
#' @return Invisibly, the value of \code{shiny::runApp} (called for its side
#'   effect of running the app).
#'
#' @details
#' Because the DHS Program data-use agreement prohibits redistributing microdata
#' or sending it to third parties, the app is designed to be run locally and
#' never transmits the loaded file.
#'
#' @examples
#' if (interactive()) {
#'   run_tfgbv_app()
#' }
#' @export
run_tfgbv_app <- function(launch.browser = TRUE, ...) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("run_tfgbv_app() requires the 'shiny' package.", call. = FALSE)
  }
  app_dir <- system.file("shiny", "tfgbv_app", package = "dhsTFGBV")
  if (!nzchar(app_dir)) {
    stop("Could not locate the bundled Shiny app.", call. = FALSE)
  }
  shiny::runApp(app_dir, launch.browser = launch.browser, ...)
}
