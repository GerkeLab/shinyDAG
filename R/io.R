# DAGs are saved as JSON so the files are readable, diffable and safe to load.
dag_to_json <- function(dag, title = NULL, description = NULL) {
  one_or_null <- function(x) if (length(x)) x
  out <- list(
    shinydag = 2L,
    title = title,
    description = description,
    arrow = dag$arrow,
    font = dag$font,
    padding = dag$padding,
    exposure = one_or_null(dag$exposure),
    outcome = one_or_null(dag$outcome),
    adjusted = I(dag$adjusted),
    nodes = unname(Map(function(id, n) c(list(id = id), n), names(dag$nodes), dag$nodes)),
    edges = unname(dag$edges)
  )
  out <- out[!vapply(out, is.null, logical(1)) | names(out) %in% c("exposure", "outcome")]
  jsonlite::toJSON(out, auto_unbox = TRUE, pretty = TRUE, null = "null")
}

# Saved files and autosaves are outside input, so every field is checked and
# rebuilt through the same functions the app uses to edit a DAG.
dag_from_json <- function(txt) {
  x <- tryCatch(
    jsonlite::fromJSON(txt, simplifyVector = FALSE),
    error = function(e) dag_abort("That file isn't valid JSON.")
  )
  tryCatch(
    dag_from_list(x),
    shinydag_error = function(e) stop(e),
    error = function(e) dag_abort("That file doesn't look like a shinyDAG file.")
  )
}

dag_from_list <- function(x) {
  if (!is.list(x) || is.null(x$nodes)) {
    dag_abort("That file doesn't look like a shinyDAG file.")
  }
  field <- function(item, name, default = NULL) {
    value <- item[[name]] %||% default
    if (is.null(value) || is.list(value) || length(value) != 1) {
      dag_abort('The file is missing a valid "', name, '" value.')
    }
    value
  }

  dag <- dag_new()
  for (node in x$nodes) {
    id <- as.character(field(node, "id"))
    if (!grepl("^n[0-9]+$", id) || id %in% names(dag$nodes)) {
      dag_abort("The file has an invalid or repeated node id.")
    }
    name <- trimws(as.character(field(node, "name")))
    px <- suppressWarnings(as.integer(field(node, "x")))
    py <- suppressWarnings(as.integer(field(node, "y")))
    if (is.na(px) || is.na(py)) {
      dag_abort("The file has a node without a grid position.")
    }
    check_cell(dag, px, py)
    check_name(dag, name)
    dag$nodes[[id]] <- node_default(name, px, py)
    dag <- dag_style_node(
      dag, id,
      label = as.character(field(node, "label", "")),
      color_text = as.character(field(node, "color_text", "Black")),
      color_fill = as.character(field(node, "color_fill", "White")),
      color_draw = as.character(field(node, "color_draw", "Black"))
    )
  }
  for (edge in x$edges) {
    from <- as.character(field(edge, "from"))
    to <- as.character(field(edge, "to"))
    if (!is.null(dag$edges[[edge_key(from, to)]]) || !is.null(dag$edges[[edge_key(to, from)]])) {
      dag_abort("The file lists the same arrow twice.")
    }
    dag <- dag_toggle_edge(dag, from, to)
    dag <- dag_style_edge(
      dag, edge_key(from, to),
      angle = field(edge, "angle", 0L),
      color = as.character(field(edge, "color", "Black")),
      lty = as.character(field(edge, "lty", "solid")),
      lwd = as.character(field(edge, "lwd", "thin"))
    )
  }
  dag <- dag_set_exposure(dag, as.character(unlist(x$exposure)))
  dag <- dag_set_outcome(dag, as.character(unlist(x$outcome)))
  dag <- dag_set_adjusted(dag, as.character(unlist(x$adjusted)))
  dag_set_options(
    dag,
    arrow = as.character(field(x, "arrow", "stealth")),
    font = as.character(field(x, "font", "sans")),
    padding = field(x, "padding", 0)
  )
}
