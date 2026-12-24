# Open the built site in headless Chrome as a first-time visitor would, load an
# example, and wait for the figure and the dagitty results.
#
#   Rscript dev/check-site.R [site directory, default "site"]
#
# Stops with an error if a step fails. Needs Chrome and the chromote package.
# The figure is typeset by the TeX engine the app fetches, so this needs
# internet access too.

args <- commandArgs(trailingOnly = TRUE)
site <- if (length(args)) args[[1]] else "site"

check_site <- function(site) {
  if (!file.exists(file.path(site, "index.html"))) {
    stop("No site in '", site, "'. Build one with dev/build-site.R.", call. = FALSE)
  }

  # GitHub Pages serves a project site under /<repository>/, so serve it the
  # same way here. httpuv answers static requests from a background thread,
  # which keeps the server going while this script waits on the browser.
  port <- httpuv::randomPort()
  server <- httpuv::startServer(
    "127.0.0.1", port,
    list(staticPaths = list("/shinyDAG" = httpuv::staticPath(site, indexhtml = TRUE)))
  )
  on.exit(httpuv::stopServer(server), add = TRUE)

  browser <- chromote::ChromoteSession$new()
  on.exit(browser$parent$close(), add = TRUE)

  js <- function(code) {
    out <- tryCatch(
      browser$Runtime$evaluate(code, awaitPromise = TRUE, returnByValue = TRUE),
      error = function(e) NULL
    )
    if (is.null(out$result$value)) NULL else jsonlite::fromJSON(out$result$value)
  }
  # Shinylive runs the app in an iframe on the same origin.
  in_app <- function(body) {
    js(sprintf(
      "(() => {
        const frame = document.querySelector('iframe');
        let d = null;
        try { d = frame && frame.contentDocument; } catch (e) {}
        if (!d) return JSON.stringify({ ok: false, seen: 'the app has not started' });
        %s
      })()",
      body
    ))
  }
  wait_for <- function(what, body, seconds) {
    started <- Sys.time()
    repeat {
      Sys.sleep(1)
      state <- in_app(body)
      took <- as.numeric(difftime(Sys.time(), started, units = "secs"))
      if (isTRUE(state$ok)) {
        message(sprintf("ok  %s (%.0f s)", what, took))
        return(invisible(state))
      }
      if (took > seconds) {
        stop(
          "Gave up after ", seconds, " seconds waiting for this step: ", what,
          ". Last seen: ", if (is.null(state$seen)) "nothing" else state$seen,
          call. = FALSE
        )
      }
    }
  }

  browser$Page$navigate(sprintf("http://127.0.0.1:%d/shinyDAG/", port))

  wait_for("the app loads", "
    return JSON.stringify({
      ok: window.crossOriginIsolated && d.querySelector('#pad svg') !== null,
      seen: 'cross-origin isolated: ' + window.crossOriginIsolated + ', at ' + location.href
    });", 180)

  in_app("
    d.querySelector('[id^=example_]').click();
    return JSON.stringify({ ok: true });")

  wait_for("an example's figure is drawn", "
    const p = d.getElementById('preview');
    return JSON.stringify({
      ok: p.dataset.status === 'ok' && p.querySelector('svg') !== null,
      seen: 'preview ' + p.dataset.status + ': ' + p.innerText.trim().slice(0, 300)
    });", 180)

  wait_for("dagitty lists the adjustment sets", "
    const text = d.getElementById('diagnostics').innerText.trim();
    return JSON.stringify({ ok: /adjustment sets/i.test(text), seen: text.slice(0, 300) });", 60)

  invisible(TRUE)
}

check_site(site)
