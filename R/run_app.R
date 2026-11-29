#' Launch the adlR Shiny application
#'
#' Opens the interactive application of the package. It lets you load a data
#' file (text or Excel), choose the target, explanatory and illustrative
#' variables, fit a linear discriminant analysis (with optional standardization
#' and variable selection), read the results and classify new observations.
#'
#' @param ... Further arguments passed to \code{\link[shiny]{runApp}},
#'   for example \code{launch.browser = TRUE}.
#' @return No return value, called for its side effect (launching the app).
#' @export
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
run_app <- function(...) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("Package 'shiny' is required: install.packages(\"shiny\").")
  }
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("Package 'readxl' is required: install.packages(\"readxl\").")
  }
  app_dir <- system.file("shiny", package = "adlR")
  if (app_dir == "") {
    stop("The application could not be found. Try reinstalling 'adlR'.")
  }
  shiny::runApp(app_dir, ...)
}