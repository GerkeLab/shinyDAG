test_that("latex_available() finds a TinyTeX that is not on the PATH", {
  skip_on_cran()
  skip_on_os("windows")
  skip_if_not_installed("tinytex")

  # the shape of a TinyTeX installation: bin/<platform>/tlmgr is a symlink
  # into texmf-dist, and the LaTeX programs sit next to it
  root <- file.path(withr::local_tempdir(), "TinyTeX")
  bin <- file.path(root, "bin", "some-platform")
  scripts <- file.path(root, "texmf-dist", "scripts", "texlive")
  dir.create(bin, recursive = TRUE)
  dir.create(scripts, recursive = TRUE)
  writeLines("#!/bin/sh", file.path(scripts, "tlmgr.pl"))
  Sys.chmod(file.path(scripts, "tlmgr.pl"), "755")
  file.symlink(file.path(scripts, "tlmgr.pl"), file.path(bin, "tlmgr"))

  withr::local_envvar(PATH = "")
  withr::local_options(tinytex.tlmgr.path = file.path(bin, "tlmgr"))
  expect_true(latex_available())

  withr::local_options(tinytex.tlmgr.path = file.path(root, "nowhere", "tlmgr"))
  expect_false(latex_available())
})

test_that("compile_pdf() makes a PDF and leaves nothing behind", {
  skip_on_cran()
  skip_if_not(latex_available(), "LaTeX is not installed")
  work <- withr::local_tempdir()
  withr::local_dir(work)
  out <- withr::local_tempfile(fileext = ".pdf")

  suppressWarnings(compile_pdf(tikz_document(dag_tikz(small_dag())), out))
  expect_identical(readBin(out, "raw", 5), charToRaw("%PDF-"))
  expect_identical(list.files(work), character())
  expect_identical(Sys.getenv("openout_any", unset = NA), NA_character_)
})

test_that("compile_pdf() runs LaTeX with no shell and no writes outside its directory", {
  skip_on_cran()
  skip_if_not(latex_available(), "LaTeX is not installed")
  work <- withr::local_tempdir()
  withr::local_dir(work)
  elsewhere <- withr::local_tempdir()
  by_shell <- file.path(elsewhere, "shell.txt")
  by_write <- file.path(elsewhere, "write.txt")
  document <- tikz_document(paste0(
    "\\immediate\\write18{touch ", by_shell, "}",
    "\\newwrite\\out\\immediate\\openout\\out=", by_write, " ",
    "\\immediate\\write\\out{x}\\immediate\\closeout\\out ",
    "\\begin{tikzpicture}\\node{A};\\end{tikzpicture}"
  ))

  try(suppressWarnings(suppressMessages(compile_pdf(document, withr::local_tempfile()))), silent = TRUE)
  expect_false(file.exists(by_shell))
  expect_false(file.exists(by_write))
  expect_identical(list.files(work), character())
})
