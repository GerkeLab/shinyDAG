`%||%` <- function(x, y) if (is.null(x)) y else x

# Signals a problem the app should show to the user rather than crash on.
dag_abort <- function(...) {
  stop(structure(
    class = c("shinydag_error", "error", "condition"),
    list(message = paste0(...), call = NULL)
  ))
}

str_and <- function(x) {
  n <- length(x)
  if (n <= 1) {
    return(paste(x))
  }
  if (n == 2) {
    return(paste(x, collapse = " and "))
  }
  paste0(paste(x[-n], collapse = ", "), ", and ", x[n])
}

write_utf8 <- function(text, file) {
  writeLines(enc2utf8(as.character(text)), file, useBytes = TRUE)
}
