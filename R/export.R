latex_available <- function() {
  requireNamespace("tinytex", quietly = TRUE) && nzchar(Sys.which("pdflatex"))
}

# Compile a LaTeX document to PDF with the local LaTeX installation.
#
# The document can hold LaTeX that the user typed. Shell escape is forced off
# and TeX may only write inside its own directory, but nothing stops it from
# reading: since TeX Live 2026 the `openin_any` setting is a no-op, so a
# document can \input any file the R process can read. That is why PDF export
# is for local use and stays off in an app other people can reach.
compile_pdf <- function(document, file) {
  dir <- tempfile("shinydag-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  write_utf8(document, file.path(dir, "DAG.tex"))

  old <- Sys.getenv("openout_any", unset = NA)
  Sys.setenv(openout_any = "p")
  on.exit(if (is.na(old)) Sys.unsetenv("openout_any") else Sys.setenv(openout_any = old), add = TRUE)

  # TeX writes its log and auxiliary files to the working directory.
  owd <- setwd(dir)
  on.exit(setwd(owd), add = TRUE)
  pdf <- tinytex::latexmk("DAG.tex", engine = "pdflatex", engine_args = "-no-shell-escape")
  file.copy(file.path(dir, basename(pdf)), file, overwrite = TRUE)
  invisible(file)
}
