# dagitty model code for the DAG. With `use = "ids"` the variables are the
# internal node ids, so no user text reaches dagitty's parser and any name is
# safe; `use = "names"` is the readable form for export.
dag_dagitty_code <- function(dag, use = c("names", "ids")) {
  use <- match.arg(use)
  ids <- names(dag$nodes)
  if (!length(ids)) {
    return("dag {\n}")
  }
  vars <- if (use == "ids") {
    stats::setNames(ids, ids)
  } else {
    stats::setNames(paste0('"', gsub('"', "'", node_names(dag), fixed = TRUE), '"'), ids)
  }

  x <- vapply(dag$nodes, function(n) n$x, integer(1))
  y <- vapply(dag$nodes, function(n) n$y, integer(1))
  # dagitty measures y downward, the opposite of the sketch pad.
  pos <- sprintf('pos="%d,%d"', x - min(x), max(y) - y)
  status <- ifelse(
    ids %in% dag$exposure, "exposure,",
    ifelse(ids %in% dag$outcome, "outcome,", ifelse(ids %in% dag$adjusted, "adjusted,", ""))
  )
  node_lines <- sprintf("  %s [%s%s]", vars[ids], status, pos)
  edge_lines <- vapply(
    dag$edges,
    function(e) sprintf("  %s -> %s", vars[[e$from]], vars[[e$to]]),
    character(1)
  )
  paste(c("dag {", node_lines, edge_lines, "}"), collapse = "\n")
}

# Adjustment sets and open paths between the exposure and the outcome.
# Returns NULL until both are chosen.
dag_diagnostics <- function(dag) {
  if (!length(dag$exposure) || !length(dag$outcome)) {
    return(NULL)
  }
  g <- dagitty::dagitty(dag_dagitty_code(dag, use = "ids"))
  to_names <- function(x) {
    hits <- gregexpr("\\bn[0-9]+\\b", x)
    regmatches(x, hits) <- lapply(regmatches(x, hits), function(ids) node_names(dag)[ids])
    x
  }
  open_paths <- function(...) {
    p <- dagitty::paths(g, Z = dag$adjusted, ...)
    trimws(as.character(p$paths[as.logical(p$open)]))
  }
  open_all <- open_paths()
  open_causal <- open_paths(directed = TRUE)
  sets <- dagitty::adjustmentSets(g)

  list(
    adjustment_sets = lapply(unname(unclass(sets)), function(s) unname(node_names(dag)[as.character(unlist(s))])),
    open_causal = to_names(open_causal),
    open_noncausal = to_names(setdiff(open_all, open_causal))
  )
}

# An R script that rebuilds the DAG with dagitty and plots it with ggdag.
dag_r_code <- function(dag) {
  model <- dag_dagitty_code(dag, use = "names")
  model <- gsub("\\", "\\\\", model, fixed = TRUE)
  model <- gsub("'", "\\'", model, fixed = TRUE)
  has_question <- length(dag$exposure) && length(dag$outcome)
  paste(
    c(
      "library(dagitty)",
      "library(ggdag)",
      "library(ggplot2)",
      "",
      paste0("dag <- dagitty('", model, "')"),
      "",
      if (has_question) c(
        "# Minimal sufficient adjustment sets for the effect of the exposure on the outcome",
        "adjustmentSets(dag)",
        ""
      ),
      "# dagitty measures y downward and ggplot2 upward, so the y axis is reversed",
      "# to draw the DAG the way it was sketched.",
      paste(
        if (has_question) "ggdag_status(dag) +" else "ggdag(dag) +",
        "theme_dag() +",
        "scale_y_reverse(expand = expansion(c(0.2, 0.2)))",
        sep = "\n  "
      ),
      ""
    ),
    collapse = "\n"
  )
}
