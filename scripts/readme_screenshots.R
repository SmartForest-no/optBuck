# ==============================================================================
# scripts/readme_screenshots.R: screenshots for README.md (man/figures/).
# Uses only the anonymised inst/extdata/example.hpr and the sanitized NFI data.
#   Rscript scripts/readme_screenshots.R
# ==============================================================================
root <- normalizePath(getwd(), winslash = "/")
stopifnot(file.exists(file.path(root, "R", "helpers_paths.R")))
Sys.setenv(OPTBUCK_ROOT = root, NOT_CRAN = "true", OPTBUCK_LANG = "en")
options(chromote.timeout = 60)
suppressMessages(pkgload::load_all(root, quiet = TRUE))
source(file.path(root, "audits", "helpers_audit.R"))
dir <- file.path(root, "man", "figures"); dir.create(dir, recursive = TRUE, showWarnings = FALSE)
ex <- file.path(root, "inst", "extdata", "example.hpr")
audit_browser_start()
res <- tryCatch({
  app <- audit_app_driver(file.path(root, "inst", "app"), name = "readme_shots", load_timeout = 60000,
                          timeout = 240000, width = 1400, height = 900)
  shot <- function(name) { f <- file.path(dir, name); unlink(f); app$get_screenshot(f); cat("saved", name, "\n") }
  nav <- function(v) { app$set_inputs(main_nav = v, wait_ = FALSE); app$wait_for_idle(); Sys.sleep(1) }
  app$wait_for_js("document.fonts.status === 'loaded'", timeout = 30000)
  nav("stems")
  app$set_inputs(tree_source = "hpr", wait_ = FALSE); app$wait_for_idle()
  app$upload_file(hs_upload = ex)
  app$wait_for_js("document.querySelector('#hs_validation') && /376/.test(document.querySelector('#hs_validation').innerText)", timeout = 120000)
  app$wait_for_idle(); Sys.sleep(2); shot("app-stems.png")
  nav("prices"); Sys.sleep(2); shot("app-assortments.png")
  nav("check"); app$wait_for_js("!!document.getElementById('chk_run')", timeout = 30000)
  app$click("chk_run")
  app$wait_for_js("!!document.querySelector('#chk_fig_degree img')", timeout = 240000)
  app$wait_for_idle(); Sys.sleep(2); shot("app-bucking-analysis.png")
  nav("stems"); app$set_inputs(tree_source = "nfi", wait_ = FALSE); app$wait_for_idle(); Sys.sleep(1)
  nav("simulator"); app$click("run_btn")
  app$wait_for_js("!document.getElementById('run_btn').disabled && !!document.querySelector('#summary_cards .ro-value')", timeout = 240000)
  app$wait_for_idle(); Sys.sleep(2); shot("app-simulator.png")
  "done"
}, error = function(e) paste("ERROR:", conditionMessage(e)), finally = audit_browser_stop())
cat("result:", res, "\n")
# Crop the tall full-page shots to the part the README shows.
crop <- function(f, y1, y2) { im <- png::readPNG(file.path(dir, f)); y2 <- min(y2, dim(im)[1])
  png::writePNG(im[y1:y2, , , drop = FALSE], file.path(dir, f)) }
crop("app-assortments.png", 1, 1000)
crop("app-bucking-analysis.png", 1, 1480)
crop("app-simulator.png", 1, 480)
