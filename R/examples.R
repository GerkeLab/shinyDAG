# Example DAGs shipped with the package, as list(slug = list(title, description, dag)).
load_examples <- function(dir = system.file("examples", package = "shinyDAG")) {
  files <- sort(list.files(dir, pattern = "[.]json$", full.names = TRUE))
  examples <- lapply(files, function(file) {
    txt <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    meta <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
    list(title = meta$title, description = meta$description, dag = dag_from_json(txt))
  })
  stats::setNames(examples, sub("[.]json$", "", basename(files)))
}
