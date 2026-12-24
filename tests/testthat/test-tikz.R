test_that("dag_tikz() lays the nodes out as a matrix with edges between cells", {
  expect_snapshot(cat(dag_tikz(small_dag())))
})

test_that("styled and adjusted nodes get a named style", {
  dag <- dag_set_adjusted(small_dag(), "n4")
  dag <- dag_style_node(dag, "n2", label = "$M_1$", color_fill = "SteelBlue", color_text = "White")
  dag <- dag_style_edge(dag, "n4_n3", angle = -15, color = "DarkRed", lty = "dashed", lwd = "very thick")
  dag <- dag_set_options(dag, arrow = "triangle 45")
  expect_snapshot(cat(dag_tikz(dag)))
})

test_that("the bundled examples render the TikZ they did in 1.0", {
  for (slug in c("classic-confounding", "differential-loss-to-follow-up", "mediator-with-confounding", "selection-bias")) {
    expect_snapshot(cat(dag_tikz(example_dag(slug))))
  }
})

test_that("empty grid positions between nodes become empty cells", {
  dag <- dag_add_node(dag_add_node(dag_new(), 2, 5, "A"), 4, 3, "B")
  tikz <- dag_tikz(dag)
  expect_match(tikz, "  A & ~ & ~  \\\\\n  ~ & ~ & ~  \\\\\n  ~ & ~ & B  \\\\\n", fixed = TRUE)
  expect_no_match(tikz, "\\path", fixed = TRUE)
})

test_that("an empty DAG has no TikZ", {
  expect_identical(dag_tikz(dag_new()), "")
})

test_that("node names are escaped unless a custom label is set", {
  dag <- dag_add_node(dag_new(), 1, 1, "BMI > 30 & age_50")
  expect_match(dag_tikz(dag), "BMI \\textgreater  30 \\& age\\_50", fixed = TRUE)
  dag <- dag_style_node(dag, "n1", label = "$\\mathrm{BMI} > 30$")
  expect_match(dag_tikz(dag), "$\\mathrm{BMI} > 30$", fixed = TRUE)
})

test_that("tikz_document() wraps the picture in a standalone document", {
  expect_snapshot(cat(tikz_document(dag_tikz(small_dag()), font = "sans", padding = 5)))
  expect_no_match(tikz_document("x", font = "serif"), "familydefault", fixed = TRUE)
})
