test_that("dag_dagitty_code() writes names, roles and positions", {
  expect_snapshot(cat(dag_dagitty_code(dag_set_adjusted(small_dag(), "n4"))))
  expect_snapshot(cat(dag_dagitty_code(small_dag(), use = "ids")))
  expect_identical(dag_dagitty_code(dag_new()), "dag {\n}")
})

test_that("diagnostics need an exposure and an outcome", {
  dag <- small_dag()
  expect_null(dag_diagnostics(dag_set_exposure(dag, "")))
  expect_null(dag_diagnostics(dag_new()))
})

test_that("a confounder is the minimal adjustment set and opens a back-door path", {
  d <- dag_diagnostics(small_dag())
  expect_identical(d$adjustment_sets, list("C"))
  expect_identical(d$open_causal, "E -> M -> Y")
  expect_identical(d$open_noncausal, "E <- C -> Y")

  adjusted <- dag_diagnostics(dag_set_adjusted(small_dag(), "n4"))
  expect_identical(adjusted$open_noncausal, character())
  expect_identical(adjusted$open_causal, "E -> M -> Y")
})

test_that("adjusting for a collider opens the path, as in the README example", {
  # Hernan et al. 2004, Figure 6A: U -> D, U -> L, L -> C, E -> C
  dag <- dag_new()
  for (name in c("E", "D", "U", "L", "C")) {
    cell <- next_free_cell(dag)
    dag <- dag_add_node(dag, cell[["x"]], cell[["y"]], name)
  }
  id <- function(name) names(node_names(dag))[node_names(dag) == name]
  for (edge in list(c("U", "D"), c("U", "L"), c("L", "C"), c("E", "C"))) {
    dag <- dag_toggle_edge(dag, id(edge[[1]]), id(edge[[2]]))
  }
  dag <- dag_set_outcome(dag_set_exposure(dag, id("E")), id("D"))

  expect_identical(dag_diagnostics(dag)$open_noncausal, character())
  conditioned <- dag_diagnostics(dag_set_adjusted(dag, id("C")))
  expect_identical(conditioned$open_noncausal, "E -> C <- L <- U -> D")
  closed <- dag_diagnostics(dag_set_adjusted(dag, c(id("C"), id("L"))))
  expect_identical(closed$open_noncausal, character())
})

test_that("node names never reach dagitty's parser", {
  dag <- small_dag()
  dag <- dag_rename_node(dag, "n4", 'Smoking "pack-years" -> n1 {x}')
  d <- dag_diagnostics(dag)
  expect_identical(d$adjustment_sets, list('Smoking "pack-years" -> n1 {x}'))
  expect_identical(d$open_noncausal, 'E <- Smoking "pack-years" -> n1 {x} -> Y')
})

test_that("an empty adjustment set means nothing needs adjusting", {
  dag <- dag_add_node(dag_add_node(dag_new(), 1, 1, "E"), 2, 1, "Y")
  dag <- dag_toggle_edge(dag, "n1", "n2")
  dag <- dag_set_outcome(dag_set_exposure(dag, "n1"), "n2")
  expect_identical(dag_diagnostics(dag)$adjustment_sets, list(character()))
})

test_that("dag_r_code() produces a script that parses and rebuilds the DAG", {
  dag <- dag_rename_node(small_dag(), "n4", "Crohn's")
  code <- dag_r_code(dag)
  expect_snapshot(cat(code))
  exprs <- parse(text = code)
  assignment <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")), exprs)[[1]]
  g <- dagitty::dagitty(eval(assignment[[3]][[2]]))
  expect_setequal(names(g), c("E", "M", "Y", "Crohn's"))
  expect_identical(dagitty::exposures(g), "E")
  expect_identical(dagitty::outcomes(g), "Y")
})
