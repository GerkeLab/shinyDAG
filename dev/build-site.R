# Build shinyDAG as a static site that runs in the browser with Shinylive.
#
#   Rscript dev/build-site.R [output directory, default "site"]
#
# Run from the package root. Any web server can host the result.

args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[[1]] else "site"

app <- file.path(tempdir(), "shinydag-site-app")
unlink(app, recursive = TRUE)
dir.create(file.path(app, "lib"), recursive = TRUE)

# shinyDAG has no compiled code, so a copy installed here runs unchanged under
# WebAssembly. Help pages are left out to keep the download small.
install.packages(
  ".",
  lib = file.path(app, "lib"), repos = NULL, type = "source", quiet = TRUE,
  INSTALL_opts = c("--no-docs", "--no-html", "--no-test-load")
)
stopifnot(file.copy(file.path("dev", "site-app.R"), file.path(app, "app.R")))

# dagitty reaches its JavaScript engine through webR's SharedArrayBuffer
# channel, which browsers only allow on a cross-origin isolated page. Static
# hosts such as GitHub Pages can't send the headers for that, but Shinylive's
# service worker adds them when the address carries `coi=1`.
isolate <- '<script>
  (function () {
    var url = new URL(window.location.href);
    if (url.searchParams.get("coi") !== "1") {
      url.searchParams.set("coi", "1");
      window.location.replace(url.href);
    }
  })();
</script>'

# Shinylive says nothing under Rscript unless `quiet` is turned off.
shinylive::export(
  app, out,
  quiet = FALSE,
  template_params = list(title = "shinyDAG", include_in_head = isolate)
)
