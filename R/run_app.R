#' Run app app
#'
#' This function launches the Shiny app for the Beta-Binomial Conjugate
#'
#' @importFrom shiny runApp
#'
#'
#' @export
#'
#' @examples NULL
run_app <- function(){
  shiny::runApp(
    system.file("shiny", package = "Lab3DSA5403DittenberFA25"),
    launch.browser = TRUE
  )
}
