# Shiny app of optBuck, the bucking simulator.
# The app files are evaluated in an environment whose parent is the package namespace, so they can use
# its internal functions.

library(shiny)
suppressPackageStartupMessages({
  library(bslib)
  library(reactable)
  library(rhandsontable)
  library(arrow)
})

# runApp() sets the working directory to the app directory.
APP_DIR <- normalizePath(getwd(), winslash = "/")

# ---- the package ---------------------------------------------------------------------
if (!isNamespaceLoaded("optBuck")) {
  src_root <- normalizePath(file.path(APP_DIR, "..", ".."), winslash = "/", mustWork = FALSE)
  if (file.exists(file.path(src_root, "DESCRIPTION")) && requireNamespace("pkgload", quietly = TRUE))
    suppressPackageStartupMessages(pkgload::load_all(src_root, quiet = TRUE))      # development
  else loadNamespace("optBuck")
}
# The app is evaluated in its own environment whose parent is the optBuck namespace, not the global
# environment: objects in the user's workspace (a get_root_dir(), a read_hpr(), ...) never mask the
# package's functions. Lookup order: app environment, namespace, imports, base, then the search path.
app_env <- new.env(parent = asNamespace("optBuck"))
app_env$APP_DIR <- APP_DIR
app_env$ROOT <- asNamespace("optBuck")$get_root_dir()   # the package folder (installed) or the repository root (development)

# ---- app files ---------------------------------------------------------------
for (.f in c("setup.R", "theme.R", "helpers_ui.R", "helpers_validation.R",
             "helpers_upload.R", "helpers_jobs.R", "tuning.R", "check_report.R", "check.R", "help.R", "app_ui.R", "server_scenarios.R",
             "app_server.R")) {
  sys.source(file.path(APP_DIR, .f), envir = app_env, keep.source = FALSE)
}
rm(.f)

# ---- launch -----------------------------------------------------------------
shinyApp(app_env$ui, app_env$server)
