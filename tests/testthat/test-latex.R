test_that("escape_latex() escapes text and leaves inline math alone", {
  # These 20 cases are the regression suite carried over from shinyDAG 1.0.
  cases <- list(
    c("$m^2$",           "$m^2$"),
    c("a $m^2$",         "a $m^2$"),
    c("$m^2$ b",         "$m^2$ b"),
    c("a $m^2$ b",       "a $m^2$ b"),
    c("a $e=$$m^2$ b",   "a $e=$$m^2$ b"),
    c("a $$ math",       "a \\$\\$ math"),
    c("\\textbackslash", "\\textbackslash textbackslash"),
    c("# of",            "\\# of"),
    c("$ amount",        "\\$ amount"),
    c("my $$ is",        "my \\$\\$ is"),
    c("$m $$ m$",        "$m $$ m$"),
    c("$$ is $mc^2$",    "\\$\\$ is $mc^2$"),
    c("a > b",           "a \\textgreater  b"),
    c("a < b",           "a \\textless  b"),
    c("a % b",           "a \\% b"),
    c("a_b",             "a\\_b"),
    c("a & b",           "a \\& b"),
    c("a & b \\ c",      "a \\& b \\textbackslash  c"),
    c("{a}",             "\\{a\\}"),
    c("a ~ b",           "a \\~{} b")
  )
  for (case in cases) {
    expect_identical(escape_latex(case[[1]]), case[[2]], info = case[[1]])
  }
})

test_that("escape_latex() handles the cases 1.0 got wrong", {
  # \^ is an accent command, so a bare caret needs an empty argument
  expect_identical(escape_latex("x^2"), "x\\^{}2")
  # text between two math chunks used to repeat the closing dollar
  expect_identical(escape_latex("$a$ & $b$"), "$a$ \\& $b$")
  # an unmatched dollar after a math chunk used to drop the rest of the text
  expect_identical(escape_latex("$x$ costs $5"), "$x$ costs \\$5")
  # quotes are ordinary characters in LaTeX and are not escaped
  expect_identical(escape_latex("Crohn's"), "Crohn's")
  expect_identical(escape_latex("plain"), "plain")
})

test_that("chunk_math() marks which chunks are math", {
  chunks <- chunk_math("a $x$ b")
  expect_identical(as.vector(chunks), c("a ", "$x$", " b"))
  expect_identical(attr(chunks, "is_math"), c(FALSE, TRUE, FALSE))
  expect_identical(attr(chunk_math("no math"), "is_math"), FALSE)
  expect_identical(attr(chunk_math("\\$5 and \\$6"), "is_math"), FALSE)
})
