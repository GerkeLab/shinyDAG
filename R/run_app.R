#' Run shinyDAG
#'
#' Opens the shinyDAG app: sketch a DAG on a grid, see it typeset as a TikZ
#' figure, check adjustment sets and open paths, and download the result.
#'
#' The figure is typeset in the browser, so LaTeX is not needed to use the
#' app. The browser downloads the TeX engine the first time it draws a
#' preview, which needs an internet connection.
#'
#' @param pdf Offer PDF downloads compiled by the LaTeX installation on this
#'   machine? The default, `NULL`, turns this on in an interactive R session
#'   when the tinytex package and a LaTeX installation are both found. Leave it off
#'   for an app that other people can reach: it runs LaTeX on input they
#'   control, and LaTeX can read any file that the R process can.
#' @param ... Options for [shiny::shinyApp()], such as `port` or
#'   `launch.browser`.
#'
#' @return A Shiny app object. Printing it starts the app, which is what
#'   happens when `run_app()` is called at the console.
#' @export
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
run_app <- function(pdf = NULL, ...) {
  pdf <- pdf %||% (interactive() && latex_available())
  shiny::addResourcePath("shinydag", system.file("www", package = "shinyDAG"))
  shiny::shinyApp(app_ui(pdf), app_server(pdf), options = list(...))
}
