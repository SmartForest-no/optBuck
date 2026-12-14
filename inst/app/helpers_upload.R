# app/helpers_upload.R
#
# Purpose : Price files for the runs and uploads to price set A or B
#           (Phase 4c/4d). R/helpers_price_matrix.R reads, validates and writes
#           price matrices (and merges an uploaded price file into a scenario,
#           upload_price_set()); here a price set is written to the file the
#           backend reads, and one assortment's prices are uploaded.


#' Write a price matrix to a temporary long CSV for the backend. The caller
#' removes the file after the run.
write_price_file <- function(pm) {
  ensure_tempdir()
  path <- tempfile(pattern = "optbuck_prices_", fileext = ".csv")
  pm_export(pm_prices(pm), path)       # never the hidden Distribution column
  path
}


#' Upload prices for one assortment (the detail panel's upload): the
#' file's rows for `key` replace that assortment's prices; rows for other
#' assortments are ignored and listed in `ignored`.
#'
#' @return list(ok, pm, ignored, errors, warnings).
upload_assortment_prices <- function(path, filename, defs, pm, key) {
  keys <- assortment_table_keys(defs)
  cur  <- pm_minimal(pm)
  up <- read_price_matrix_upload(path, filename, cur,
                                 matrix_keys = keys[defs$PriceType == "matrix"], alias = key_aliases(defs))
  out <- list(ok = FALSE, pm = NULL, ignored = character(0),
              errors = up$errors, warnings = character(0))
  if (length(up$errors) > 0L) return(out)
  long <- up$long
  if (!all(PM_REQUIRED_COLS %in% names(long))) {
    out$errors <- sprintf("Long price files need the columns %s.", paste(PM_REQUIRED_COLS, collapse = ", "))
    return(out)
  }
  long <- long[, PM_REQUIRED_COLS, drop = FALSE]
  out$ignored <- setdiff(unique(as.character(long$ProductKey)), key)
  mine <- long[long$ProductKey %in% key, , drop = FALSE]
  if (nrow(mine) == 0L) {
    out$errors <- sprintf("The file has no prices for %s.", key)
    return(out)
  }
  v <- check_price_set(defs, pm_bind(cur[cur$ProductKey != key, , drop = FALSE], mine))
  out$ok <- isTRUE(v$ok); out$pm <- v$pm
  out$errors <- v$errors; out$warnings <- v$warnings
  out
}
