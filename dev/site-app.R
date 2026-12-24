# Entry point of the static (Shinylive) site. dev/build-site.R copies this to
# app.R next to `lib/`, an installed copy of shinyDAG.

# Shinylive decides which packages to ship by reading this file, and it can't
# see inside the installed copy, so shinyDAG's dependencies are named here.
suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dagitty)
})

# The browser has no package library to install shinyDAG into. Loading it
# through a variable keeps Shinylive from looking for it in a repository.
package <- "shinyDAG"
getExportedValue(loadNamespace(package, lib.loc = normalizePath("lib")), "run_app")(pdf = FALSE)
