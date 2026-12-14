# ==============================================================================
# audits/audit_42_example_in_app.R  (2026-12-14)
#
# Purpose : The example file in the app (tab 1, .hpr stems): "Use the example file" loads inst/extdata/
#           example.hpr, and the file's bucking instructions and stems are then used by tabs 2, 4 and 5
#           exactly as for an uploaded file.
#
# Checks  :
#  1.  The .hpr panel of tab 1 has the button "Use the example file"; the page shows the new tab names
#  2.  After the click: "example.hpr: ... stems read" in tab 1, and a line saying where its assortments went
#  3.  Tab 2: both bucking instructions say "Assortments from: example.hpr (tab 1)" and list the file's own
#      assortments (not the standard ones)
#  4.  Tab 4 offers the file's two sawlog assortments for tuning
#  5.  Tab 5 names example.hpr as its file, and the check runs (stems counted, no error)
#  6.  The example file of the package is still there afterwards (the app never deletes it)
#  7.  The session's temp folder is deleted while the app runs (before the example is used and again before the
#      bucking analysis): the app recreates it and every step above still works
#
# Verdict : PASS / FAIL (helpers_audit.R)
# Outputs : outputs/app_smoke/audit_42_example_in_app.{csv,txt}
# Usage   : Rscript audits/audit_42_example_in_app.R
# ==============================================================================

root_dir <- local({
  is_root <- function(d) file.exists(file.path(d, "R", "helpers_paths.R"))
  env <- Sys.getenv("OPTBUCK_ROOT", unset = "")
  if (nzchar(env)) {
    d <- normalizePath(env, winslash = "/", mustWork = FALSE)
    if (!is_root(d)) stop("Project root '", d, "' (from OPTBUCK_ROOT) does not contain R/helpers_paths.R.", call. = FALSE)
  } else {
    d <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
    while (!is_root(d) && dirname(d) != d) d <- dirname(d)
    if (!is_root(d)) stop("Cannot locate the project root: set OPTBUCK_ROOT, or run from inside the project directory.", call. = FALSE)
  }
  d
})
Sys.setenv(OPTBUCK_ROOT = root_dir)
suppressMessages(pkgload::load_all(root_dir, quiet = TRUE))
source(file.path(root_dir, "audits", "helpers_audit.R"))

out_dir <- path_output("app_smoke", root_dir = root_dir)
ensure_dir(out_dir)
audit_txt <- file.path(out_dir, "audit_42_example_in_app.txt")
audit_csv <- file.path(out_dir, "audit_42_example_in_app.csv")
init_audit_log(audit_txt)
E <- new.env(parent = emptyenv())
rec <- function(check, result, detail = "") record_check(E, check, result, detail, log_path = audit_txt)
PASS <- "PASS"; FAIL <- "FAIL"
ok <- function(x) if (isTRUE(x)) PASS else FAIL

example <- system.file("extdata", "example.hpr", package = "optBuck")
Sys.setenv(NOT_CRAN = "true", OPTBUCK_LANG = "en", OPTBUCK_N_PLOTS = "5", OPTBUCK_TUNE_MAX_ITER = "2")
options(chromote.timeout = 30)
audit_browser_start()
app <- audit_app_driver(file.path(root_dir, "inst", "app"), name = "audit42", load_timeout = 60 * 1000,
                        timeout = 120 * 1000, width = 1400, height = 1000)
if (!inherits(app, "AppDriver")) {
  rec("Check 01: the app starts", FAIL, paste("start error:", app))
} else {
  txt <- function(sel) tryCatch(paste(app$get_text(sel), collapse = " "), error = function(e) "")
  js  <- function(code) tryCatch(app$get_js(code), error = function(e) NA)
  go  <- function(tab) { app$set_inputs(main_nav = tab, wait_ = FALSE); app$wait_for_idle() }
  err <- tryCatch({
    nav <- js("Array.from(document.querySelectorAll('#main_nav .nav-link')).map(function(a){ return a.textContent.trim(); }).join('|')")
    go("stems"); app$set_inputs(tree_source = "hpr", wait_ = FALSE); app$wait_for_idle()
    btn <- js("(document.getElementById('hs_use_example') || {innerText: ''}).innerText.trim()")
    rec("Check 01: tab 1 (.hpr stems) has the button 'Use the example file'; the tabs have their new names",
        ok(identical(btn, "Use the example file") &&
           identical(nav, "1 Stem data|2 Bucking instructions|3 Simulation|4 Price tuning|5 Bucking analysis|Help")),
        sprintf("button '%s'; tabs %s", btn, nav))

    kill_tempdir <- function() { d <- tryCatch(app$get_values(export = TRUE)$export$session_tempdir, error = function(e) NULL)
      if (is.character(d) && length(d) == 1L && dir.exists(d)) { unlink(d, recursive = TRUE); !dir.exists(d) } else FALSE }
    killed1 <- kill_tempdir()
    app$click("hs_use_example")
    app$wait_for_js("document.querySelector('#hs_validation .pm-msg-ok, #hs_validation .pm-msg-error') !== null", timeout = 90 * 1000)
    app$wait_for_idle(); Sys.sleep(2)
    t1 <- txt("#hs_validation")
    rec("Check 02: after the click tab 1 reports the stems read and says its assortments are in A and B",
        ok(grepl("example.hpr: [0-9]+ stems read", t1) && grepl("loaded in bucking instructions A and B (tab 2)", t1, fixed = TRUE)),
        gsub("\\s+", " ", t1))

    go("prices"); Sys.sleep(3)
    la <- txt("#src_line_a"); lb <- txt("#src_line_b"); tbl <- txt("#tbl_asm_a")
    rec("Check 03: tab 2: A and B take the assortments of example.hpr (not the standard ones)",
        ok(grepl("Assortments from: example.hpr (tab 1)", la, fixed = TRUE) && grepl("Assortments from: example.hpr (tab 1)", lb, fixed = TRUE) &&
           !grepl("Standard assortments", la, fixed = TRUE) && grepl("Sagt", tbl)),
        sprintf("A: '%s' | B: '%s' | table starts: %s", la, lb, substr(gsub("\\s+", " ", tbl), 1, 80)))

    go("tuning")
    app$wait_for_js("document.getElementById('tn_main').innerText.indexOf('Assortments to tune') >= 0", timeout = 30 * 1000)
    t4 <- gsub("\\s+", " ", txt("#tn_main"))
    rec("Check 04: tab 4 offers the two sawlog assortments of the file",
        ok(grepl("Spruce – Sagtømmer gran", t4, fixed = TRUE) && grepl("Pine – Sagtømmer furu", t4, fixed = TRUE)), t4)

    go("check")
    f5 <- txt("#chk_main")
    killed2 <- kill_tempdir()
    app$set_inputs(chk_dummy = 1L, allow_no_input_binding_ = TRUE)       # any event: the next flush recreates the folder
    app$click("chk_run")
    app$wait_for_js("document.querySelector('#chk_results .section-label') !== null || document.querySelector('#chk_results .note-warning') !== null", timeout = 300 * 1000)
    app$wait_for_idle(); Sys.sleep(2)
    r5 <- gsub("\\s+", " ", txt("#chk_results"))
    rec("Check 05: tab 5 names example.hpr and the check runs on its stems",
        ok(grepl("File: example.hpr", f5, fixed = TRUE) && grepl("Stems in the file", r5, fixed = TRUE) && !grepl("could not be checked|failed", r5)),
        sprintf("%s | %s", gsub("\\s+", " ", substr(f5, 1, 40)), substr(r5, 1, 160)))
  }, error = function(e) conditionMessage(e))
  if (is.character(err)) rec("Check 00: the audit ran to the end", FAIL, err)
  rec("Check 07: the session temp folder was deleted twice while the app ran; the app recreated it and tabs 1, 2, 4 and 5 worked",
      ok(isTRUE(killed1) && isTRUE(killed2) && dir.exists(app$get_values(export = TRUE)$export$session_tempdir)),
      sprintf("deleted before the example: %s, before the check: %s", killed1, killed2))
  rec("Check 06: the example file of the package is still there after the session's use", ok(file.exists(example) && file.size(example) > 1e5),
      sprintf("%s, %s bytes", example, file.size(example)))
  try(app$stop(), silent = TRUE)
}
audit_browser_stop()
write_audit_outputs(E$results, audit_csv, audit_txt)
cat("Audit 42 complete.\n")
