# ==============================================================================
# R/api.R  (roadmap 8, step 8, 2026-11-05)
#
# The exported functions of optBuck, with their documentation (roxygen2) and examples on the synthetic
# fixtures. The files of the package otherwise use plain comments, so only this file makes man pages.
# ==============================================================================

#' optBuck: bucking simulator and bucking analysis for harvester files
#'
#' Reads StanForD 2010 harvester production files (.hpr) and product instructions (.pin), finds the
#' cutting pattern that gives the highest value for each stem (backward induction on the stem
#' profile), compares the harvester's recorded bucking with the best possible one, and offers a Shiny
#' app ([run_app()]) for comparing two sets of bucking instructions.
#'
#' The workflows as functions: bucking instructions ([read_instructions()], [write_instructions()], [default_instructions()]),
#' bucking ([buck_stem()], [buck_tree_list()], [buck_nfi()], [buck_hpr()]), comparison of two sets of bucking instructions
#' ([compare_instructions()]), price tuning ([tune_prices()]) and the evaluation of a production file
#' ([bucking_check()]). The default price matrices are illustrative.
#'
#' @keywords internal
"_PACKAGE"

# The synthetic fixture of the package (invented stems, no real data).
.fixture <- function(name) extdata_path("inputs", "test_fixtures", name)

# Species group key -> "spruce", "pine" or "none", guessed from the group names.
.species_map_of <- function(h) setNames(guess_hpr_species(h$species$name, h$species$user_id), h$species$key)

#' Start the optBuck app
#'
#' Opens the app (five tabs: stem data, bucking instructions, simulation, price tuning, bucking analysis).
#' The packages the app needs are installed with optBuck (`Imports`); NFI stem profiles are built on
#' first use of the built-in NFI source (about 3 minutes, once). Bucking instructions A and B start with the standard
#' assortments, whose default price matrices are illustrative.
#'
#' @param launch.browser Passed to [shiny::runApp()].
#' @param ... Further arguments of [shiny::runApp()], for example `port`.
#' @return Does not return while the app runs.
#' @examples
#' \dontrun{
#' optBuck::run_app()
#' }
#' @export
run_app <- function(launch.browser = TRUE, ...) {
  shiny::runApp(app_dir(), launch.browser = launch.browser, ...)
}

#' Read the instruction of an .hpr file
#'
#' Species groups, products, price matrices, permitted grades and length distributions of a StanForD
#' 2010 harvester production file. The stems, coordinates, dates and names of the file are not read.
#'
#' @name read_hpr
#' @param path An .hpr file, a gzipped .hpr, or a .zip with an .hpr.
#' @param filename Name used in messages (its extension decides how a .zip is read).
#' @usage read_hpr(path, filename = basename(path))
#' @return A list with `ok`, `errors`, `warnings`, `species`, `products`, `unclassified_keys`, `grade_names`.
#' @examples
#' f <- system.file("extdata", "inputs", "test_fixtures",
#'   "hpr_example_synthetic.hpr", package = "optBuck")
#' h <- read_hpr(f)
#' h$ok
#' h$species
#' @export
NULL

#' Read the measured stems of an .hpr file
#'
#' Streams the file in chunks and returns the measured stem profiles (positions and diameters from the
#' felling cut), never the stems' coordinates, dates or names.
#'
#' @name read_hpr_stems
#' @param path,filename As for [read_hpr()].
#' @param defs The result of [read_hpr()], if already read.
#' @param chunk_bytes Bytes per chunk (the result does not depend on it).
#' @param estimate_profiles If the file has recorded logs but no `StemDiameters`, estimate the stem profiles from
#'   the log diameters and DBH (taperNOR/TapeR); the stems are then marked in `stems$estimated`.
#' @param logs The file's recorded logs ([read_hpr_logs()]`$logs`), if already read (used for the estimate).
#' @usage read_hpr_stems(path, filename = basename(path), defs = NULL,
#'   chunk_bytes = HPR_STEM_CHUNK_BYTES, estimate_profiles = TRUE, logs = NULL)
#' @return A list with `ok`, `stems` (one row per stem), `species` and the points of the profiles.
#' @examples
#' f <- system.file("extdata", "inputs", "test_fixtures",
#'   "hpr_check_synthetic.hpr", package = "optBuck")
#' st <- read_hpr_stems(f)
#' st$ok
#' nrow(st$stems)
#' @export
NULL

#' Read the recorded logs of an .hpr file
#'
#' One row per recorded log: stem, product, start position (recorded, else the sum of the previous
#' lengths), length, cutting reason, volumes and diameters; recorded waste is the file's unclassified
#' product; a cut is manual unless its reason is "Automatic" or "Spinning".
#'
#' @name read_hpr_logs
#' @param path,filename,defs,chunk_bytes As for [read_hpr_stems()].
#' @usage read_hpr_logs(path, filename = basename(path), defs = NULL,
#'   chunk_bytes = HPR_STEM_CHUNK_BYTES)
#' @return A list with `ok` and `logs` (a data.frame).
#' @examples
#' f <- system.file("extdata", "inputs", "test_fixtures",
#'   "hpr_check_synthetic.hpr", package = "optBuck")
#' lg <- read_hpr_logs(f)
#' table(lg$logs$manual)
#' @export
NULL

#' Permitted quality grades of each product of an .hpr file
#'
#' @name hpr_permitted_grades
#' @param hpr The result of [read_hpr()].
#' @usage hpr_permitted_grades(hpr)
#' @return A data.frame with one row per product, species group and permitted grade (grade `NA`: all grades).
#' @examples
#' f <- system.file("extdata", "inputs", "test_fixtures",
#'   "hpr_example_synthetic.hpr", package = "optBuck")
#' head(hpr_permitted_grades(read_hpr(f)))
#' @export
NULL

#' The bucking instructions of an .hpr file
#'
#' Turns the products and prices of a harvester file into an assortment table and a price matrix, the
#' form the simulator and [write_pin()] use.
#'
#' @param path An .hpr or .pin file.
#' @param species_map Named character: species group key -> "spruce", "pine" or "none"; default: guessed
#'   from the group names.
#' @param manual_ok Also price the cells marked "Only logs bucked manually allowed".
#' @return A list with `ok`, `defs` (assortments), `pm` (prices), `species_map`, `warnings`.
#' @examples
#' f <- system.file("extdata", "inputs", "test_fixtures",
#'   "hpr_example_synthetic.hpr", package = "optBuck")
#' sc <- hpr_instructions(f)
#' sc$ok
#' sc$defs$Name
#' @export
hpr_instructions <- function(path, species_map = NULL, manual_ok = FALSE) {
  .product_instructions(path, basename(path), species_map, manual_ok)
}

# The bucking instructions of a product file (.hpr, .pin, .hpr.gz or .zip); `filename` decides how it is read.
.product_instructions <- function(path, filename, species_map = NULL, manual_ok = FALSE) {
  h <- read_product_file(path, filename)
  if (!isTRUE(h$ok)) return(h)
  smap <- if (is.null(species_map)) .species_map_of(h) else species_map
  sc <- hpr_to_scenario(h, smap, manual_ok = manual_ok)
  if (isTRUE(sc$ok)) sc$species_map <- smap
  sc
}

#' Buck the measured stems of an .hpr file
#'
#' Finds the best cutting pattern of every measured stem under the file's own products and prices, or
#' under other bucking instructions.
#'
#' @param path An .hpr file (gzipped or zipped also).
#' @param species_map Named character: species group key -> "spruce", "pine" or "none"; default: guessed.
#' @param workers Number of workers (default: all but one core; use 1 for none).
#' @param instructions `NULL` (the file's own instruction, see [hpr_instructions()]) or bucking instructions from
#'   [read_instructions()] / [default_instructions()], or the path of an optBuck file.
#' @param scenario Deprecated, use `instructions`.
#' @return The result list of the backend: `selected_logs_all` (one row per log), `tree_summary` (one row
#'   per stem), `product_summary`, `per_m3_summary` and more, and `instruction` (the assortments, prices
#'   and species map used; [write_hpr()] takes them by default).
#' @examples
#' if (requireNamespace("taperNOR", quietly = TRUE)) {
#'   f <- system.file("extdata", "inputs", "test_fixtures",
#'     "hpr_check_synthetic.hpr", package = "optBuck")
#'   r <- buck_hpr(f, workers = 1)
#'   head(r$tree_summary)
#' }
#' @export
buck_hpr <- function(path, species_map = NULL, workers = NULL, instructions = NULL, scenario = NULL) {
  if (!is.null(scenario)) { .deprecated_arg("scenario", "instructions"); instructions <- scenario }
  if (!is.null(workers)) { old <- options(optbuck.workers = as.integer(workers)); on.exit(options(old), add = TRUE) }
  h <- read_hpr(path); if (!isTRUE(h$ok)) stop(paste(h$errors, collapse = " "), call. = FALSE)
  smap <- if (is.null(species_map)) .species_map_of(h) else species_map
  st <- read_hpr_stems(path, defs = h); if (!isTRUE(st$ok)) stop(paste(st$errors, collapse = " "), call. = FALSE)
  if (is.null(instructions)) {
    sc <- hpr_to_scenario(h, smap); if (!isTRUE(sc$ok)) stop(paste(sc$errors, collapse = " "), call. = FALSE)
  } else sc <- .instructions_arg(instructions, "instructions")
  s <- list(type = "hpr", obj = st)
  .buck_one(s, sc, smap, .workers(NULL))
}

#' Buck trees from their diameter and height
#'
#' Stem profiles come from taperNOR (spruce or pine, Norwegian taper model); the best cutting pattern is
#' found under bucking instructions, by default [default_instructions()], whose price matrices are illustrative.
#'
#' @param dbh_cm Diameter at breast height over bark (cm), one value per tree.
#' @param height_m Total height (m).
#' @param species "spruce" or "pine" (recycled).
#' @param workers Number of workers (default 1).
#' @param instructions `NULL` ([default_instructions()]) or bucking instructions from [read_instructions()], or the
#'   path of an optBuck file.
#' @param scenario Deprecated, use `instructions`.
#' @return The result list of the backend (`selected_logs_all`, `tree_summary`, ...) and `instruction`
#'   (the assortments and prices used).
#' @examples
#' if (requireNamespace("taperNOR", quietly = TRUE)) {
#'   r <- buck_stem(dbh_cm = c(28, 34), height_m = c(22, 25), species = "spruce")
#'   r$selected_logs_all[, c("treid", "ProductKey", "LogLength", "value_nok")]
#' }
#' @export
buck_stem <- function(dbh_cm, height_m, species = "spruce", workers = 1L, instructions = NULL, scenario = NULL) {
  if (!is.null(scenario)) { .deprecated_arg("scenario", "instructions"); instructions <- scenario }
  n <- length(dbh_cm)
  df <- data.frame(tree_id = as.character(seq_len(n)), species = rep_len(species, n), dbh = as.character(dbh_cm),
                   height = as.character(rep_len(height_m, n)), stringsAsFactors = FALSE)
  .buck_one(.stems_arg(df), .instructions_or_default(instructions), NULL, .workers(workers))
}

#' Compare the harvester's bucking with the best possible bucking
#'
#' For each stem of an .hpr file the recorded logs are valued like candidates of the optimiser (same
#' price volume, class and price) and compared with the best possible bucking under the file's own
#' instruction: only the products with at least 1 % of a species' recorded logs are used, recorded waste logs are
#' defect zones, cells marked "Only logs bucked manually allowed" may be used with the file's price,
#' and stems whose recorded logs cover less than half of the measured stem are left out. The bucking
#' yield index (apteringsgrad) is the recorded value divided by the best possible value.
#'
#' @section The harvester's own logs:
#' The best possible bucking cuts its own logs at the lower limit of their length class, in 10 cm steps.
#' It may also use any of the harvester's recorded logs, at its exact position and with its recorded
#' value, so it is never worth less than the recorded bucking and no stem's yield index exceeds 1.
#' These recorded logs need not follow the bucking instructions. This applies to the bucking check
#' only, not to simulations or price tuning.
#'
#' In `logs$optimal`, `recorded_candidate` is `TRUE` for a log that is one of the harvester's own, and
#' `deviates_from` names the instructions it does not follow, separated by "; " (empty if none, and for
#' every other log):
#'
#' * `product`: a product the best bucking may otherwise not use (`used_only`);
#' * `length limit`, `diameter limit`: outside the product's length classes, or top or butt diameter limits;
#' * `grade`: covers a stem quality the product does not permit;
#' * `butt log rule`: a butt-log-only product higher up, or a product barred from the butt log;
#' * `waste zone`: covers wood where only waste may be cut (`reject_zones`);
#' * `manual-only cell`: a price cell marked "Only logs bucked manually allowed" (only with
#'   `manual_ok = FALSE`; otherwise every log may use these cells).
#'
#' Cells where bucking is forbidden have no price, so such a recorded log is never used. `stems` has the
#' number of these logs per stem (`n_opt_recorded`, and `n_opt_deviating` for those that deviate), and
#' `deviations` the totals over the stems checked (`n_logs`, `n_stems`, `by_rule`).
#'
#' @name bucking_check
#' @param path An .hpr file.
#' @param species_map Named character: species group key -> "spruce", "pine" or "none"; default: guessed.
#' @param filename Name for messages.
#' @param reject_zones Treat recorded waste logs as defect zones.
#' @param used_only Use only the products the harvester used (at least 1 % of a species' recorded logs).
#' @param manual_ok Let the best bucking use cells marked "Only logs bucked manually allowed".
#' @param progress `NULL` or a function called with "read", "opt", "val" and "tab".
#' @param root Package root (default: found automatically).
#' @param stage,prep,b Internal: the three stages of the app's background job.
#' @usage bucking_check(path, species_map = NULL, filename = basename(path), reject_zones = TRUE,
#'   used_only = TRUE, manual_ok = TRUE, progress = NULL, root = get_root_dir(),
#'   stage = "all", prep = NULL, b = NULL)
#' @return A list with `key_figures` (yield index per species), `stems`, `logs`, `assortments`,
#'   `manual`, `defect`, `top`, `length_dist`, `deviations`, `control` and more; `ok = FALSE` and
#'   `errors` when the file cannot be checked.
#' @examples
#' if (requireNamespace("taperNOR", quietly = TRUE)) {
#'   f <- system.file("extdata", "inputs", "test_fixtures",
#'     "hpr_check_synthetic.hpr", package = "optBuck")
#'   old <- options(optbuck.workers = 1)   # in this process; default: all but one core
#'   x <- bucking_check(f)
#'   print(x$key_figures[, c("scope", "stems", "value_rec", "value_opt", "yield")])
#'   options(old)
#' }
#' @export
NULL

#' Write bucking instructions as a StanForD 2010 product instruction (.pin)
#'
#' [write_instructions()] writes the same file, or an optBuck spreadsheet, by the extension of the path.
#'
#' @param instructions Bucking instructions from [hpr_instructions()], [read_instructions()] or [default_instructions()] (a list
#'   with `defs` and `pm`).
#' @param scenario Deprecated, use `instructions`.
#' @param path Output file.
#' @return A list with `ok` and `path` (or `errors`).
#' @examples
#' f <- system.file("extdata", "inputs", "test_fixtures",
#'   "hpr_example_synthetic.hpr", package = "optBuck")
#' out <- write_pin(hpr_instructions(f), tempfile(fileext = ".pin"))
#' out$ok
#' @export
write_pin <- function(instructions, path, scenario = NULL) {
  if (!is.null(scenario)) { .deprecated_arg("scenario", "instructions"); instructions <- scenario }
  pin_export_scenario(instructions$defs, instructions$pm, path)
}

#' Write the result of [buck_hpr()] as a StanForD 2010 .hpr
#'
#' The file is a copy of the source with the simulated logs instead of the recorded ones; stem
#' coordinates are never written. Only results bucked from the measured stems of an .hpr file can be
#' written: for any other result (single trees, a tree list, inventory trees) and for a `source` that
#' holds none of the result's stems the function stops with an error.
#'
#' @param result The result of [buck_hpr()].
#' @param source The .hpr file that was bucked.
#' @param path Output file.
#' @param instructions The bucking instructions the result was made with (default: the ones stored in the result,
#'   `result$instruction`, else [hpr_instructions()] of `source`).
#' @param scenario Deprecated, use `instructions`.
#' @return A list with `ok`, `path`, `n_stems`, `n_logs`.
#' @examples
#' if (requireNamespace("taperNOR", quietly = TRUE)) {
#'   f <- system.file("extdata", "inputs", "test_fixtures",
#'     "hpr_check_synthetic.hpr", package = "optBuck")
#'   r <- buck_hpr(f, workers = 1)
#'   write_hpr(r, f, tempfile(fileext = ".hpr"))$ok
#' }
#' @export
write_hpr <- function(result, source, path, instructions = NULL, scenario = NULL) {
  if (!is.null(scenario)) { .deprecated_arg("scenario", "instructions"); instructions <- scenario }
  .check_hpr_result(result)
  h <- read_hpr(source); if (!isTRUE(h$ok)) stop(paste(h$errors, collapse = " "), call. = FALSE)
  smap <- .species_map_of(h)
  used <- result$instruction
  if (!is.null(used$species_map) && setequal(names(used$species_map), names(smap))) smap <- used$species_map[names(smap)]
  if (is.null(instructions)) instructions <- if (!is.null(used)) used else hpr_instructions(source, species_map = smap)
  instructions <- .instructions_arg(instructions, "instructions")
  out <- hpr_export_result(path, data.frame(path = source, name = basename(source), stringsAsFactors = FALSE),
                           setNames(unname(smap), tolower(trimws(h$species$name))), result, instructions$defs, instructions$pm)
  if (isTRUE(out$ok) && out$n_stems == 0L) {
    unlink(path)
    stop("write_hpr(): none of the result's stems is in the source file; nothing was written. ",
         "Give the .hpr file that was bucked.", call. = FALSE)
  }
  out
}

# write_hpr() copies the stems of an .hpr file, so only a result bucked from them can be written.
.check_hpr_result <- function(result) {
  if (is.list(result) && identical(result$tree_source, "hpr")) return(invisible(TRUE))
  what <- if (!is.list(result) || is.null(result$selected_logs_all)) "is not a bucking result"
          else if (identical(result$tree_source, "tree_list")) "was bucked from a tree list (or single trees)"
          else "was bucked from inventory (NFI) trees"
  stop("write_hpr() needs a result bucked from the stems of an .hpr file (see buck_hpr()); this one ",
       what, ", so it has no .hpr stems to write.", call. = FALSE)
}

#' Build the NFI stem profile cache
#'
#' The built-in NFI source needs taperNOR profiles of 101,156 trees. They are built on first use; this
#' builds them in advance (about 3 minutes on one core, about 200 MB of parquet in
#' `tools::R_user_dir("optBuck", "cache")`, or the folder in `options(optbuck.cache_dir)`).
#'
#' @name build_nfi_cache
#' @param root Package root (default: found automatically).
#' @param out_dir Output folder.
#' @param plots `NULL` (all plots) or plot IDs.
#' @param progress `NULL` or a function(done, total).
#' @param chunk Trees per chunk.
#' @param workers Number of workers (1: sequential).
#' @usage build_nfi_cache(root = get_root_dir(), out_dir = nfi_cache_dir(root), plots = NULL,
#'   progress = NULL, chunk = 5000L, workers = 1L)
#' @return Invisibly, the number of profile rows written.
#' @examples
#' \dontrun{
#' build_nfi_cache(progress = function(done, total) message(done, " of ", total, " trees"))
#' }
#' @export
NULL

# Functions of the base packages used without a prefix, and column names used in dplyr/arrow expressions.
#' @importFrom stats setNames aggregate predict ave median quantile
#' @importFrom utils head tail
#' @noRd
NULL
utils::globalVariables(c("plot_block", "plot_id_github", "csv_lines"))
