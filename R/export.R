latex_available <- function() {
  requireNamespace("tinytex", quietly = TRUE) && nzchar(Sys.which("pdflatex"))
}

# Compile a LaTeX document to PDF with the local LaTeX installation.
#
# The document can hold LaTeX that the user typed, so TeX runs with shell
# escape off and may only read and write inside its own directory.
compile_pdf <- function(document, file) {
  dir <- tempfile("shinydag-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  tex <- file.path(dir, "DAG.tex")
  write_utf8(document, tex)

  vars <- c("openin_any", "openout_any")
  old <- Sys.getenv(vars, unset = NA)
  Sys.setenv(openin_any = "p", openout_any = "p")
  on.exit(
    {
      was_set <- !is.na(old)
      if (any(was_set)) do.call(Sys.setenv, as.list(old[was_set]))
      Sys.unsetenv(vars[!was_set])
    },
    add = TRUE
  )

  pdf <- tinytex::latexmk(tex, engine = "pdflatex", engine_args = "-no-shell-escape")
  file.copy(pdf, file, overwrite = TRUE)
  invisible(file)
}
