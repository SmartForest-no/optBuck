# ==============================================================================
# data-raw/readme_screenshots.R: screenshots for README.md (man/figures/).
# Uses only the synthetic inst/extdata/example.hpr. 2x device scale, cropped to
# the relevant panel; scenario B has a flat spruce sawlog price so the comparison shows.
#   Rscript data-raw/readme_screenshots.R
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
  cs <- app$get_chromote_session()
  cs$Emulation$setDeviceMetricsOverride(width = 1400L, height = 900L, deviceScaleFactor = 2, mobile = FALSE)
  # Screenshot of the box spanned by two elements' tops/bottoms (CSS px, whole page).
  # Selectors starting with "js:" are JavaScript expressions that return an element.
  el_js <- function(sel) if (startsWith(sel, "js:")) substring(sel, 4) else sprintf("document.querySelector(%s)", jsonlite::toJSON(sel, auto_unbox = TRUE))
  shot <- function(name, top_sel, bottom_sel, bottom_extra = 0, pad = 12, top_extra = 0, max_h = Inf, clip_x = FALSE) {
    r <- app$get_js(sprintf("(function(){var a=(%s).getBoundingClientRect(),b=(%s).getBoundingClientRect();
      return [a.top+window.scrollY, b.bottom+window.scrollY, a.left, a.width];})()", el_js(top_sel), el_js(bottom_sel)))
    y1 <- max(0, r[[1]] - pad - top_extra); y2 <- min(r[[2]] + pad + bottom_extra, y1 + max_h)
    d <- cs$Page$captureScreenshot(format = "png", captureBeyondViewport = TRUE,
           clip = list(x = if (clip_x) r[[3]] else 0, y = y1, width = if (clip_x) r[[4]] else 1400, height = y2 - y1, scale = 1))
    f <- file.path(dir, name); writeBin(jsonlite::base64_dec(d$data), f); cat("saved", name, "
")
  }
  heading_js <- function(txt) sprintf("js:Array.from(document.querySelectorAll('#chk_results *')).filter(function(e){return e.children.length===0 && e.textContent.trim()===%s;})[0]", jsonlite::toJSON(txt, auto_unbox = TRUE))
  nav <- function(v) { app$set_inputs(main_nav = v, wait_ = FALSE); app$wait_for_idle(); Sys.sleep(1) }
  app$wait_for_js("document.fonts.status === 'loaded'", timeout = 30000)
  nav("stems")
  app$set_inputs(tree_source = "hpr", wait_ = FALSE); app$wait_for_idle()
  app$upload_file(hs_upload = ex)
  app$wait_for_js("document.querySelector('#hs_validation') && /610/.test(document.querySelector('#hs_validation').innerText)", timeout = 120000)
  app$wait_for_idle(); Sys.sleep(2)
  # Scenario B: a flat price (600 NOK/m3) for the spruce sawlog.
  nav("prices")
  app$run_js("var r = Array.from(document.querySelectorAll('#tbl_asm_b .rt-tbody .rt-tr')).find(function(x){ return /Sagt.mmer gran/.test(x.innerText); }); if (r) r.click();")
  app$wait_for_idle(); Sys.sleep(1)
  app$click("asm_edit_b"); app$wait_for_idle(); Sys.sleep(1)
  app$set_inputs(asm_price_type = "flat", wait_ = FALSE); app$wait_for_idle()
  app$set_inputs(asm_price = 600, wait_ = FALSE); app$wait_for_idle()
  app$click("asm_save"); app$wait_for_idle(); Sys.sleep(2)
  shot("app-assortments.png", "#tbl_asm_a", "#tbl_asm_a", pad = 12, top_extra = 250, bottom_extra = 560)
  nav("simulator"); app$click("run_btn")
  app$wait_for_js("!document.getElementById('run_btn').disabled && !!document.querySelector('#summary_cards .ro-value')", timeout = 240000)
  app$wait_for_idle(); Sys.sleep(3)
  shot("app-simulator.png", "js:document.querySelector('#summary_cards').closest('.card')", "js:document.querySelector('#summary_cards').closest('.card')", pad = 0, max_h = 1300, clip_x = TRUE)
  nav("check"); app$wait_for_js("!!document.getElementById('chk_run')", timeout = 30000)
  app$click("chk_run")
  app$wait_for_js("!!document.querySelector('#chk_fig_degree img')", timeout = 240000)
  app$wait_for_idle(); Sys.sleep(3)
  shot("app-bucking-analysis.png", heading_js("Bucking yield index"), "#chk_fig_degree", pad = 16, top_extra = 20)
  "done"
}, error = function(e) paste("ERROR:", conditionMessage(e)), finally = audit_browser_stop())
cat("result:", res, "\n")
