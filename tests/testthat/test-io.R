test_that("a DAG survives a round trip through JSON", {
  dag <- dag_set_adjusted(small_dag(), "n4")
  dag <- dag_style_node(dag, "n2", label = "$M_1$", color_fill = "SteelBlue")
  dag <- dag_style_edge(dag, "n4_n3", angle = -15, color = "DarkRed", lty = "dashed")
  dag <- dag_set_options(dag, arrow = "hooks", font = "serif", padding = 2.5)
  expect_identical(dag_from_json(dag_to_json(dag)), dag)
  expect_identical(dag_from_json(dag_to_json(dag_new())), dag_new())
})

test_that("files that are not shinyDAG files are refused with a clear message", {
  expect_snapshot(error = TRUE, {
    dag_from_json("not json")
    dag_from_json('{"hello": "world"}')
    dag_from_json('{"nodes": "oops"}')
    dag_from_json('{"nodes": [{"id": "n1", "name": "A", "x": 1}]}')
  })
})

test_that("invalid content in a file is refused, not loaded", {
  json <- function(...) {
    x <- utils::modifyList(jsonlite::fromJSON(dag_to_json(small_dag()), simplifyVector = FALSE), list(...))
    jsonlite::toJSON(x, auto_unbox = TRUE)
  }
  expect_error(dag_from_json(json(arrow = "\\input{/etc/passwd}")), class = "shinydag_error")
  expect_error(dag_from_json(json(exposure = "n99")), class = "shinydag_error")
  expect_error(dag_from_json(json(padding = "wide")), class = "shinydag_error")

  two <- jsonlite::fromJSON(dag_to_json(small_dag()), simplifyVector = FALSE)
  dup <- two; dup$nodes[[2]]$x <- dup$nodes[[1]]$x; dup$nodes[[2]]$y <- dup$nodes[[1]]$y
  expect_error(dag_from_json(jsonlite::toJSON(dup, auto_unbox = TRUE)), class = "shinydag_error")
  cyc <- two; cyc$edges[[5]] <- list(from = "n3", to = "n4")
  expect_error(dag_from_json(jsonlite::toJSON(cyc, auto_unbox = TRUE)), class = "shinydag_error")
  col <- two; col$nodes[[1]]$color_fill <- "red!50}\\evil{"
  expect_error(dag_from_json(jsonlite::toJSON(col, auto_unbox = TRUE)), class = "shinydag_error")
})

test_that("the bundled examples load with a title and description", {
  examples <- load_examples(test_path("..", "..", "inst", "examples"))
  expect_named(examples, c("classic-confounding", "differential-loss-to-follow-up", "mediator-with-confounding", "selection-bias"))
  for (example in examples) {
    expect_true(nzchar(example$title))
    expect_true(nzchar(example$description))
    expect_gt(length(example$dag$nodes), 2)
    expect_length(example$dag$exposure, 1)
    expect_length(example$dag$outcome, 1)
  }
})
