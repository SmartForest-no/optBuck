# ==============================================================================
# R/api_workflows.R  (2026-12-03)
#
# Exported functions for the workflows that needed internal functions before:
# bucking instructions (read, default, write), tree lists, inventory (NFI) trees, the
# comparison of two sets of bucking instructions on the same stems and price tuning. They only
# arrange the arguments: reading, bucking, comparing and tuning are the
# functions the app uses (scenario_import(), prepare_tree_list(), the job
# pipeline of R/run_bucking.R, compare_cutting_patterns(), tuning_run()).
# ==============================================================================

# ---- bucking instructions -------------------------------------------------------------------

.as_instructions <- function(defs, pm, species_map = NULL, warnings = character(0))
  list(ok = TRUE, defs = defs, pm = pm, errors = character(0), warnings = warnings, species_map = species_map)

# An instructions argument: a list of bucking instructions, or the path of an optBuck file.
.instructions_arg <- function(x, what = "instructions") {
  if (is.character(x) && length(x) == 1L) x <- read_instructions(x)
  if (is.list(x) && isFALSE(x$ok)) stop("`", what, "`: ", paste(x$errors, collapse = " "), call. = FALSE)
  if (!is.list(x) || !is.data.frame(x$defs) || !is.data.frame(x$pm))
    stop("`", what, "` must be bucking instructions (see read_instructions(), default_instructions()) or the path of an optBuck file.",
         call. = FALSE)
  x
}

.instructions_or_default <- function(x, what = "instructions") if (is.null(x)) default_instructions() else .instructions_arg(x, what)

# Bucking instructions in the form a run takes: a price file (the caller removes it), ProductData and LengthClasses.
.instructions_run <- function(sc, what = "instructions") {
  v <- check_price_set(sc$defs, sc$pm)
  if (!isTRUE(v$ok)) stop("`", what, "`: ", paste(v$errors, collapse = " "), call. = FALSE)
  pm <- pm_minimal(sc$pm)
  p <- products_from_defs(sc$defs, pm)
  ensure_tempdir()
  path <- tempfile(pattern = "optbuck_prices_", fileext = ".csv")
  pm_export(pm, path)
  list(price_matrix_path = path, products = p$pd, length_classes = p$lc, pm = pm)
}

#' The default bucking instructions
#'
#' The default assortments (spruce and pine sawlog, pulpwood and waste) with the default price matrices.
#' **The default prices are illustrative.** They make the functions and the app usable without a price
#' list; they are not a buyer's prices and no result computed with them describes a market. Replace them
#' with your own ([read_instructions()]) for any real comparison.
#'
#' @return Bucking instructions: a list with `ok`, `defs` (the assortment table, one row per assortment; lengths of a
#'   flat-priced assortment are `MinLength_cm` to `MaxLength_cm`), `pm` (prices, long form: `ProductKey`,
#'   `LengthClass_dm`, `PriceDiameterClass_cm`, `PriceNOKperM3`, and for assortments with a target
#'   distribution `Distribution`), `errors`, `warnings` and `species_map` (`NULL`).
#' @examples
#' sc <- default_instructions()
#' sc$defs[, c("Name", "Species", "Type", "PriceType")]
#' head(sc$pm)
#' @export
default_instructions <- function() {
  pd <- load_products()
  .as_instructions(defs_from_products(pd), pm_minimal(load_price_matrix_long()))
}

#' Read bucking instructions: assortments, lengths, prices and targets
#'
#' Reads bucking instructions from
#' * an optBuck spreadsheet (`.xlsx` with a sheet `assortments`, as written by [write_instructions()] and the
#'   app): assortments, lengths, price matrices and target distributions;
#' * a price file (`.csv`, or `.xlsx` without that sheet): prices only, applied to the assortments of
#'   `base`. A long file (columns `ProductKey`, `LengthClass_dm`, `PriceDiameterClass_cm`,
#'   `PriceNOKperM3`) replaces all prices of `base`; a wide file (one grid per assortment, its
#'   `ProductKey` in the top-left cell) replaces the matrices it holds. The lengths of a matrix-priced
#'   assortment are the columns of its grid. A price file holds no target distribution;
#' * a StanForD 2010 harvester file or product instruction (`.hpr`, `.pin`, `.hpr.gz`, `.zip`): products,
#'   prices and target distributions, as [hpr_instructions()].
#'
#' @param path The file.
#' @param species_map For `.hpr`/`.pin`: named character, species group key -> "spruce", "pine" or "none";
#'   default: guessed from the group names.
#' @param manual_ok For `.hpr`/`.pin`: also price the cells marked "Only logs bucked manually allowed".
#' @param base For a price file: the bucking instructions whose assortments get the prices.
#' @param filename Name of the file (its extension decides how it is read).
#' @return Bucking instructions (see [default_instructions()]); `ok = FALSE` with `errors` when the file cannot be used.
#' @examples
#' demo <- function(name) system.file("extdata", "demo", name, package = "optBuck")
#' a <- read_instructions(demo("instructions_A.xlsx"))
#' a$defs[, c("Name", "Species", "PriceType")]
#' b <- read_instructions(demo("prices_B.xlsx"))     # a price file, applied to the default assortments
#' b$ok
#' f <- system.file("extdata", "example.hpr", package = "optBuck")
#' h <- read_instructions(f)                              # the instruction of a harvester file
#' h$defs$Name
#' @export
read_instructions <- function(path, species_map = NULL, manual_ok = FALSE, base = default_instructions(),
                          filename = basename(path)) {
  fail <- function(msg) list(ok = FALSE, errors = msg, warnings = character(0))
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) return(fail("The file does not exist."))
  ext <- tolower(tools::file_ext(filename))
  if (ext %in% c("hpr", "pin", "gz", "zip")) return(.product_instructions(path, filename, species_map, manual_ok))
  if (!ext %in% c("xlsx", "csv", "rds"))
    return(fail(sprintf("Unsupported file type '.%s' (use .xlsx, .csv, .hpr or .pin).", ext)))
  sheets <- if (ext == "xlsx") tryCatch(readxl::excel_sheets(path), error = function(e) character(0))
  if ("assortments" %in% sheets) {
    res <- scenario_import(path)
    if (!isTRUE(res$ok)) return(res)
    return(.as_instructions(res$defs, res$pm, species_map, res$warnings))
  }
  base <- .instructions_arg(base, "base")
  res <- upload_price_set(path, filename, base$defs, base$pm)
  if (!isTRUE(res$ok)) return(fail(res$errors))
  .as_instructions(base$defs, res$pm, if (is.null(species_map)) base$species_map else species_map, res$warnings)
}

#' Write bucking instructions as a spreadsheet or a product instruction
#'
#' @param instructions Bucking instructions ([read_instructions()], [default_instructions()], [hpr_instructions()], or the
#'   `instructions` of [tune_prices()]).
#' @param path Output file: `.xlsx` (the optBuck spreadsheet: assortments, price grids, target
#'   distributions; read back with [read_instructions()]) or `.pin` (StanForD 2010 product instruction, as
#'   [write_pin()]; waste assortments are not written).
#' @return A list with `ok`, `path`, `errors` and `warnings`.
#' @examples
#' sc <- default_instructions()
#' x <- write_instructions(sc, tempfile(fileext = ".xlsx"))
#' read_instructions(x$path)$ok
#' write_instructions(sc, tempfile(fileext = ".pin"))$ok
#' @export
write_instructions <- function(instructions, path) {
  sc <- .instructions_arg(instructions)
  ext <- tolower(tools::file_ext(path))
  if (ext == "xlsx") {
    scenario_export(sc$defs, sc$pm, path)
    return(list(ok = TRUE, path = path, errors = character(0), warnings = character(0)))
  }
  if (ext == "pin") {
    out <- pin_export_scenario(sc$defs, sc$pm, path)
    return(list(ok = isTRUE(out$ok), path = path, errors = as.character(out$errors),
                warnings = as.character(out$warnings)))
  }
  stop("write_instructions() writes .xlsx or .pin files (got '.", ext, "').", call. = FALSE)
}

# ---- stems -----------------------------------------------------------------------

.workers <- function(workers) if (is.null(workers)) optbuck_workers() else max(1L, as.integer(workers))

# The stems of a run: list(type = "tree_list" | "nfi" | "hpr", obj, path (the .hpr file, if one was given)).
.stems_arg <- function(stems) {
  tree_list <- function(df) {
    names(df) <- tolower(trimws(names(df)))
    p <- prepare_tree_list(df)
    if (!isTRUE(p$ok)) stop(paste(p$errors, collapse = " "), call. = FALSE)
    list(type = "tree_list", obj = p)
  }
  hpr <- function(st, path = NULL) {
    if (!isTRUE(st$ok)) stop(paste(st$errors, collapse = " "), call. = FALSE)
    list(type = "hpr", obj = st, path = path)
  }
  if (inherits(stems, "optbuck_nfi")) return(list(type = "nfi", obj = stems))
  if (is.data.frame(stems)) return(tree_list(as.data.frame(stems)))
  if (is.character(stems) && length(stems) >= 1L) {
    miss <- !file.exists(stems)
    if (any(miss)) stop("File not found: ", stems[miss][1L], call. = FALSE)
    ext <- tolower(tools::file_ext(stems))
    if (all(ext %in% c("hpr", "gz", "zip")))
      return(if (length(stems) == 1L) hpr(read_hpr_stems(stems), stems) else hpr(read_hpr_stem_files(stems)))
    if (length(stems) == 1L && ext %in% c("csv", "xlsx")) return(.stems_arg(read_tree_list(stems)))
    stop("Stems are read from .hpr files or from one tree list (.csv, .xlsx).", call. = FALSE)
  }
  if (is.list(stems)) {
    if (!is.null(stems$stems) && !is.null(stems$species)) return(hpr(stems))          # read_hpr_stems()
    if (is.data.frame(stems$trees) && "in_range" %in% names(stems$trees))             # prepare_tree_list()
      return(list(type = "tree_list", obj = stems))
    if ("data" %in% names(stems)) {                                                   # read_tree_list()
      if (length(stems$errors)) stop(paste(stems$errors, collapse = " "), call. = FALSE)
      return(tree_list(stems$data))
    }
    if (isFALSE(stems$ok)) stop(paste(stems$errors, collapse = " "), call. = FALSE)
  }
  stop("`stems` must be a tree list (file, data.frame or read_tree_list()), a select_nfi() selection, or ",
       ".hpr stems (file or read_hpr_stems()).", call. = FALSE)
}

# The species map of .hpr stems: the one given, else guessed from the stems' species groups.
.stem_species_map <- function(s, species_map) {
  if (s$type != "hpr") return(NULL)
  sp <- s$obj$species
  guess <- setNames(guess_hpr_species(sp$name, sp$user_id), sp$key)
  if (is.null(species_map)) return(guess)
  if (is.null(names(species_map)) || !all(species_map %in% c("spruce", "pine", "none")))
    stop("`species_map` must be a named character vector: species group key -> \"spruce\", \"pine\" or \"none\".",
         call. = FALSE)
  guess[intersect(names(species_map), names(guess))] <- species_map[intersect(names(species_map), names(guess))]
  guess
}

# A job (R/run_bucking.R) for the stems under one run (.instructions_run()) or two (a comparison).
.stem_job <- function(s, runs, species_map, workers, cache = TRUE) {
  a <- runs[[1L]]
  b <- if (length(runs) > 1L) runs[[2L]][c("price_matrix_path", "products", "length_classes")]
  if (s$type == "tree_list")
    return(prepare_tree_list_job(s$obj, a$price_matrix_path, products = a$products,
                                 length_classes = a$length_classes, scenario = b, workers = workers))
  if (s$type == "hpr")
    return(prepare_hpr_stems_job(s$obj, species_map, price_matrix_path = a$price_matrix_path,
                                 products = a$products, length_classes = a$length_classes, scenario = b))
  if (!isTRUE(cache)) {                       # profiles of the selected plots only, in a temporary folder
    ensure_tempdir()
    dir <- tempfile("optbuck_nfi_")
    old <- options(optbuck.cache_dir = dir)
    on.exit({ options(old); unlink(dir, recursive = TRUE) }, add = TRUE)
    build_nfi_cache(out_dir = dir, plots = s$obj$plots, workers = workers)
  } else if (!nfi_profiles_ready()) {
    message("Building the NFI stem profiles (first use only, about 3 minutes on one core) ...")
    ensure_nfi_profiles(workers = workers)
  }
  prepare_sampled_job(s$obj$params, a$price_matrix_path, products = a$products,
                      length_classes = a$length_classes, scenario = b)
}

.instruction <- function(sc, species_map) list(ok = TRUE, defs = sc$defs, pm = sc$pm, species_map = species_map)

# One set of bucking instructions on the stems: the backend's result, with `instruction`.
.buck_one <- function(s, sc, species_map, workers, cache = TRUE) {
  run <- .instructions_run(sc)
  on.exit(unlink(run$price_matrix_path), add = TRUE)
  job <- .stem_job(s, list(run), species_map, workers, cache)
  res <- finish_job(job, buck_job(job, workers))
  res$instruction <- .instruction(sc, species_map)
  res
}

#' Read a tree list
#'
#' The table of a tree list, one row per tree. Required columns: `tree_id`, `species` ("spruce" or
#' "pine") and `dbh` (cm); optional: `height` (m; missing heights are estimated when the list is bucked)
#' and `plot_id`. [buck_tree_list()] checks the values and bucks the trees.
#'
#' @name read_tree_list
#' @param path A `.csv` or `.xlsx` file (first sheet).
#' @param filename Name of the file (its extension decides how it is read).
#' @usage read_tree_list(path, filename = path)
#' @return A list with `data` (a data.frame of text columns, names in lower case; `NULL` on failure) and
#'   `errors`.
#' @examples
#' f <- system.file("extdata", "demo", "tree_list_example.csv", package = "optBuck")
#' head(read_tree_list(f)$data)
#' @export
NULL

#' Buck the trees of a tree list
#'
#' Checks the list, estimates missing heights (fieldPlot height-diameter models with at least 10 measured
#' heights of a species, calibrated reference curves with 1 to 9, uncalibrated with none), builds the
#' stem profiles with taperNOR and finds the best cutting pattern of every tree. Trees below 5 cm DBH or
#' 4.5 m height are left out (`excluded_trees`).
#'
#' @param trees A tree-list file (`.csv`, `.xlsx`), a data.frame with the columns of [read_tree_list()],
#'   or the result of [read_tree_list()].
#' @param instructions `NULL` ([default_instructions()], whose prices are illustrative), bucking instructions, or the path
#'   of an optBuck file.
#' @param scenario Deprecated, use `instructions`.
#' @param workers Number of workers (default: all but one core; use 1 for none).
#' @return The result list of the backend (`selected_logs_all`, `tree_summary` with `height_source`,
#'   `per_m3_summary`, `heights`, `excluded_trees` and more) and `instruction`.
#' @examples
#' f <- system.file("extdata", "demo", "tree_list_example.csv", package = "optBuck")
#' r <- buck_tree_list(f, workers = 1)
#' r$per_m3_summary
#' trees <- data.frame(tree_id = 1:2, species = c("spruce", "pine"),
#'                     dbh = c(27, 31), height = c(21, 20))
#' buck_tree_list(trees, workers = 1)$tree_summary[, c("treid", "total_value_nok")]
#' @export
buck_tree_list <- function(trees, instructions = NULL, workers = NULL, scenario = NULL) {
  if (!is.null(scenario)) { .deprecated_arg("scenario", "instructions"); instructions <- scenario }
  s <- .stems_arg(trees)
  if (s$type != "tree_list") stop("buck_tree_list() takes a tree list; see buck_hpr() and buck_nfi().", call. = FALSE)
  .buck_one(s, .instructions_or_default(instructions), NULL, .workers(workers))
}

# ---- inventory (NFI) trees ---------------------------------------------------------

#' Select inventory trees by stratum
#'
#' Selects trees of the sanitized Norwegian National Forest Inventory table of the package (no
#' coordinates; CC BY 4.0). Every argument is optional: `NULL` means no restriction on that variable.
#' Plots are eligible if the stratum has trees of the chosen species on them; trees below 5 cm DBH or
#' 4.5 m height are left out. The selection is the one the app makes.
#'
#' @param species "spruce", "pine" or both.
#' @param maturity_class Maturity class (hogstklasse), any of 3, 4 and 5 (production and mature
#'   forest; classes 1 and 2 are not offered). `NULL`: all three.
#' @param site_index Site index (bonitet, H40): any of 6, 8, 11, 14, 17, 20, 23, 26.
#' @param county County codes (fylkesnummer), as text or numbers, for example `c("34", "50")`.
#' @param altitude `c(min, max)` in m a.s.l., inclusive; `NA` leaves that end open.
#' @param n_plots `NULL` (every plot of the stratum) or the number of plots to draw at random (1 to 50).
#' @param seed Seed of that draw.
#' @param development_class Deprecated, use `maturity_class`.
#' @return An object of class `optbuck_nfi`: `trees` (one row per selected tree), `plots` (plot IDs of
#'   the package table) and `params` (what [buck_nfi()] passes to the backend).
#' @examples
#' sel <- select_nfi("spruce", maturity_class = 4, site_index = 17, n_plots = 3)
#' sel
#' head(sel$trees)
#' select_nfi("pine", county = "34", altitude = c(NA, 400))
#' @export
select_nfi <- function(species = c("spruce", "pine"), maturity_class = NULL, site_index = NULL, county = NULL,
                       altitude = NULL, n_plots = NULL, seed = 42L, development_class = NULL) {
  if (!is.null(development_class)) {
    if (!is.null(maturity_class)) stop("Use `maturity_class`; `development_class` is its deprecated name.", call. = FALSE)
    .deprecated_arg("development_class", "maturity_class"); maturity_class <- development_class
  }
  species <- unique(match.arg(species, c("spruce", "pine"), several.ok = TRUE))
  trees <- as.data.frame(arrow::read_parquet(extdata_path("nfi", "nfi_tree_plot_stratum_ready_github.parquet")))
  pick <- function(x, known, what) {
    if (is.null(x)) return(known)
    bad <- setdiff(x, known)
    if (length(bad) || length(x) == 0L)
      stop("Unknown ", what, ": ", paste(bad, collapse = ", "), " (use ", paste(known, collapse = ", "), ").",
           call. = FALSE)
    x
  }
  dc <- as.integer(pick(maturity_class, 3:5, "maturity_class"))
  si <- as.integer(pick(site_index, sort(unique(as.integer(trees$abonitet))), "site_index"))
  if (!is.null(county)) {
    if (is.numeric(county)) county <- sprintf("%02d", as.integer(county))
    county <- pick(as.character(county), sort(unique(as.character(trees$fylnr))), "county")
  }
  params <- list(species_group = if (length(species) == 2L) "both" else species,
                 hogstkl = sort(as.integer(outer(dc * 10L, 1:2, `+`))), abonitet = sort(si), fylnr = county,
                 all_plots = is.null(n_plots), seed = as.integer(seed))
  if (!is.null(n_plots)) {
    if (length(n_plots) != 1L || is.na(n_plots) || n_plots < 1 || n_plots > 50)
      stop("`n_plots` must be between 1 and 50 (NULL: every plot).", call. = FALSE)
    params$n_plots <- as.integer(n_plots)
  }
  if (!is.null(altitude)) {
    if (length(altitude) != 2L || (!all(is.na(altitude)) && !is.numeric(altitude)))
      stop("`altitude` must be c(min, max) in m; NA leaves an end open.", call. = FALSE)
    if (!is.na(altitude[1L])) params$hoh_min <- as.numeric(altitude[1L])
    if (!is.na(altitude[2L])) params$hoh_max <- as.numeric(altitude[2L])
  }
  sel <- select_nfi_trees(trees, params)
  if (nrow(sel$trees) == 0L) stop("No inventory trees in this stratum.", call. = FALSE)
  cols <- c("plot_id_github", "treid", "species_group", "dbh_cm", "height_m", "hogstkl", "abonitet", "fylnr", "hoh")
  out <- sel$trees[, intersect(cols, names(sel$trees)), drop = FALSE]
  rownames(out) <- NULL
  structure(list(trees = out, plots = as.character(sel$plots), params = params), class = "optbuck_nfi")
}

#' @rdname select_nfi
#' @param x A selection.
#' @param ... Not used.
#' @export
print.optbuck_nfi <- function(x, ...) {
  n <- table(factor(x$trees$species_group, levels = c("spruce", "pine")))
  cat(sprintf("Inventory selection: %d trees (%d spruce, %d pine) on %d plots.\n",
              nrow(x$trees), n[["spruce"]], n[["pine"]], length(x$plots)))
  invisible(x)
}

#' Buck inventory trees
#'
#' Bucks the trees of a [select_nfi()] selection. Their stem profiles (taperNOR) are read from a cache
#' that is built for all inventory trees on first use (about 3 minutes on one core, about 200 MB, in
#' `tools::R_user_dir("optBuck", "cache")` or `options(optbuck.cache_dir)`; see [build_nfi_cache()]).
#' Results describe the selected trees only: there are no per-area or stratum estimates.
#'
#' @param selection A [select_nfi()] selection.
#' @param instructions `NULL` ([default_instructions()], whose prices are illustrative), bucking instructions, or the path
#'   of an optBuck file.
#' @param scenario Deprecated, use `instructions`.
#' @param workers Number of workers (default: all but one core; use 1 for none).
#' @param cache `FALSE`: do not use or write the cache; build the profiles of the selected plots in a
#'   temporary folder (sensible for a few plots).
#' @return The result list of the backend (`selected_logs_all`, `tree_summary`, `per_m3_summary` and
#'   more) and `instruction`.
#' @examples
#' sel <- select_nfi("spruce", maturity_class = 4, site_index = 17, n_plots = 2)
#' r <- buck_nfi(sel, workers = 1, cache = FALSE)
#' r$per_m3_summary
#' @export
buck_nfi <- function(selection = select_nfi(), instructions = NULL, workers = NULL, cache = TRUE, scenario = NULL) {
  if (!is.null(scenario)) { .deprecated_arg("scenario", "instructions"); instructions <- scenario }
  if (!inherits(selection, "optbuck_nfi")) stop("`selection` must come from select_nfi().", call. = FALSE)
  .buck_one(.stems_arg(selection), .instructions_or_default(instructions), NULL, .workers(workers), cache)
}

# ---- comparison --------------------------------------------------------------------

# Columns <x>_a, <x>_b, <x>_diff (B - A) for the columns `cols` of two tables over the rows `ia` and `ib`
# (NA index: the side has no such row and counts as 0).
.ab_columns <- function(ta, tb, ia, ib, cols) {
  out <- list()
  for (n in names(cols)) {
    a <- as.numeric(ta[[cols[[n]]]])[ia]; b <- as.numeric(tb[[cols[[n]]]])[ib]
    a[is.na(ia)] <- 0; b[is.na(ib)] <- 0
    out[[paste0(n, "_a")]] <- a; out[[paste0(n, "_b")]] <- b; out[[paste0(n, "_diff")]] <- b - a
  }
  as.data.frame(out)
}

.compare_stems <- function(r1, r2, pm1, pm2) {
  p <- compare_cutting_patterns(r1, r2, pm1, pm2)
  t1 <- r1$tree_summary; t2 <- r2$tree_summary
  k <- .tree_key(p); i1 <- match(k, .tree_key(t1)); i2 <- match(k, .tree_key(t2))
  x <- .ab_columns(t1, t2, i1, i2, c(n_logs = "n_logs_selected", value_nok = "total_value_nok",
                                     price_volume_m3 = "total_volume_m3",
                                     commercial_volume_m3 = "commercial_volume_m3"))
  per <- function(v, m3) ifelse(m3 > 0, v / m3, NA_real_)
  na <- per(x$value_nok_a, x$commercial_volume_m3_a); nb <- per(x$value_nok_b, x$commercial_volume_m3_b)
  cbind(t1[i1, c("plot_id_github", "treid", "species_group", "dbh_cm", "height_m"), drop = FALSE], x,
        nok_per_m3_a = na, nok_per_m3_b = nb, nok_per_m3_diff = nb - na,
        pattern_differs = p$pattern_differs, changed = p$changed, row.names = NULL)
}

# One row per log of A or B; the same log = same stem, start, stop and assortment.
.compare_logs <- function(r1, r2) {
  l1 <- r1$selected_logs_all; l2 <- r2$selected_logs_all
  key <- function(l) paste(.tree_key(l), l$StartPos, l$StopPos, l$ProductKey, sep = "|")
  k1 <- key(l1); k2 <- key(l2); k <- union(k1, k2)
  i1 <- match(k, k1); i2 <- match(k, k2)
  id <- c("plot_id_github", "treid", "species_group", "StartPos", "StopPos", "LogLength", "ProductKey", "ProductType")
  head_ <- l1[i1, id, drop = FALSE]
  head_[is.na(i1), ] <- l2[i2[is.na(i1)], id, drop = FALSE]
  out <- cbind(head_, instructions = ifelse(is.na(i1), "B only", ifelse(is.na(i2), "A only", "both")),
               .ab_columns(l1, l2, i1, i2, c(value_nok = "value_nok", price_volume_m3 = "price_volume_m3",
                                             commercial_volume_m3 = "commercial_volume_m3")),
               row.names = NULL)
  out <- out[order(out$plot_id_github, out$treid, out$StartPos, out$instructions, method = "radix"), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.compare_summary <- function(r1, r2) {
  s <- summary_comparison(r1, r2)
  n <- c(nrow(r1$selected_logs_all), nrow(r2$selected_logs_all))
  rbind(data.frame(measure = "logs", a = n[1L], b = n[2L], diff = n[2L] - n[1L],
                   diff_percent = if (n[1L] > 0) 100 * (n[2L] - n[1L]) / n[1L] else NA_real_),
        data.frame(measure = s$id, a = s$a, b = s$b, diff = s$diff, diff_percent = s$pct))
}

.compare_assortments <- function(r1, r2, keys_a, keys_b) {
  x <- assortment_summary(r1, r2, keys = list(A = keys_a, B = keys_b))
  out <- data.frame(ProductKey = x$key)
  names_of <- c(logs = "logs", price_volume_m3 = "price_vol", value_nok = "value",
                nok_per_m3_contribution = "contrib", volume_share = "share")
  for (n in names(names_of)) {
    a <- x[[paste0(names_of[[n]], "_a")]]; b <- x[[paste0(names_of[[n]], "_b")]]
    out[[paste0(n, "_a")]] <- a; out[[paste0(n, "_b")]] <- b; out[[paste0(n, "_diff")]] <- b - a
  }
  out
}

#' Compare two sets of bucking instructions on the same stems
#'
#' Bucks the same stems under bucking instructions A and B (from one pass over the candidate logs, as the
#' app does) and returns tables of A, B and the difference B - A. Each set is valued with its own
#' prices, and NOK per m3 uses its own commercial volume. Stem grades of .hpr files are not used.
#'
#' @param stems A tree list (`.csv`/`.xlsx` file, data.frame or [read_tree_list()] result), a
#'   [select_nfi()] selection, or the stems of .hpr files (file paths or a [read_hpr_stems()] result).
#' @param a,b Bucking instructions ([read_instructions()], [default_instructions()], [hpr_instructions()]) or optBuck files.
#' @param species_map For .hpr stems: named character, species group key -> "spruce", "pine" or "none";
#'   default: guessed from the group names.
#' @param workers Number of workers (default: all but one core; use 1 for none).
#' @param cache For inventory trees: as in [buck_nfi()].
#' @return A list with
#'   * `stems`: one row per stem: logs, value, price volume, commercial volume and NOK per m3 as `_a`,
#'     `_b` and `_diff`; `pattern_differs` (the logs differ) and `changed` (they differ and value or
#'     volume by assortment type differs: ties of equal value are not changes);
#'   * `logs`: one row per log of A or B (`instructions`: "both", "A only", "B only"; a log is the same
#'     when stem, start, stop and assortment are), value and volumes as `_a`, `_b`, `_diff`;
#'   * `summary`: logs, total value, NOK per m3, commercial volume, price volume and sawlog share (%):
#'     `a`, `b`, `diff`, `diff_percent`;
#'   * `assortments`: logs, price volume, value, contribution to NOK per m3 and volume share per
#'     assortment (`NA` where a set of instructions does not have it);
#'   * `a`, `b`: the full results of both runs, as from the `buck_*()` functions.
#' @examples
#' demo <- function(name) system.file("extdata", "demo", name, package = "optBuck")
#' x <- compare_instructions(demo("tree_list_example.csv"),
#'                        demo("instructions_A.xlsx"), demo("instructions_B.xlsx"), workers = 1)
#' x$summary
#' head(x$stems)
#' table(x$logs$instructions)
#' x$assortments[, c("ProductKey", "logs_a", "logs_b", "value_nok_diff")]
#' @export
compare_instructions <- function(stems, a, b, species_map = NULL, workers = NULL, cache = TRUE) {
  a <- .instructions_arg(a, "a"); b <- .instructions_arg(b, "b")
  s <- .stems_arg(stems)
  smap <- .stem_species_map(s, species_map)
  workers <- .workers(workers)
  ra <- .instructions_run(a, "a"); rb <- .instructions_run(b, "b")
  on.exit(unlink(c(ra$price_matrix_path, rb$price_matrix_path)), add = TRUE)
  job <- .stem_job(s, list(ra, rb), smap, workers, cache)
  res <- finish_job(job, buck_job(job, workers))
  r1 <- res; r1$scenario <- NULL
  r2 <- res$scenario
  r1$instruction <- .instruction(a, smap); r2$instruction <- .instruction(b, smap)
  list(stems = .compare_stems(r1, r2, pm_prices(ra$pm), pm_prices(rb$pm)),
       logs = .compare_logs(r1, r2),
       summary = .compare_summary(r1, r2),
       assortments = .compare_assortments(r1, r2, assortment_table_keys(a$defs), assortment_table_keys(b$defs)),
       a = r1, b = r2)
}

# ---- price tuning ------------------------------------------------------------------

.TUNE_REASONS <- c(no_target = "no target distribution", one_length = "fewer than two priced lengths",
                   one_class = "fewer than two diameter classes",
                   mixed = "prices differ within a diameter class", flat = "flat price")

# ProductKeys of the assortments named in `x` (ProductKeys or names).
.assortment_ids <- function(defs, x) {
  keys <- assortment_table_keys(defs)
  unlist(lapply(x, function(v) {
    hit <- if (v %in% keys) v else keys[as.character(defs$Name) == v]
    if (!length(hit)) stop("Unknown assortment: ", v, " (use ", paste(keys, collapse = ", "), ").", call. = FALSE)
    hit
  }))
}

#' Tune sawlog prices towards a target length distribution
#'
#' Changes the prices of sawlog price matrices step by step until the share of logs per length class,
#' within each diameter class, comes closer to the assortment's target distribution, as the app's price
#' tuning does: a sample of the stems giving about 1,000 logs (seed 1), `max_iter` iterations, the best
#' iteration's prices rounded to whole NOK and evaluated again on all stems. The degree of fit of a
#' diameter class is 100 - half the sum of |share - target| (percent); diameter classes with fewer than
#' 20 logs are not steered. Only prices change; lengths, targets and other assortments do not. The tuned
#' prices are a steering instrument: the value at the original prices (in `trace` and `totals`) is a reference,
#' not what anyone is paid.
#'
#' The method follows Algorithm 1 in Engberg Sundström et al. (2025), without its LP weighting of earlier
#' price lists.
#'
#' @references Engberg Sundström L, Ene L, Möller JJ, Arlinger J (2025) Automatgenererade styrprislistor för skördare. Arbetsrapport 1234-2025, Skogforsk.
#'
#' @param stems As in [compare_instructions()].
#' @param instructions The bucking instructions to tune, or an optBuck file. `NULL`: the instruction of the .hpr file
#'   given as `stems`, else [default_instructions()] (illustrative prices, no targets).
#' @param assortments ProductKeys or names of the sawlog assortments to tune together. `NULL`: all that
#'   can be tuned (matrix-priced, at least two lengths and two diameter classes, one price per diameter
#'   class of the source file, and a target).
#' @param target "own": the targets of the instructions (from an optBuck spreadsheet, .hpr or .pin).
#'   "even" or "longer": replace the targets of the tuned assortments by an even distribution over the
#'   priced lengths, or one that rises with length (the app's buttons).
#' @param max_iter Number of iterations (default 60, as in the app). Each iteration changes the prices and bucks
#'   the sample again, and the prices of the iteration with the best fit are used. All iterations are run, so
#'   more iterations take longer; fewer are faster but may give a poorer fit.
#' @param species_map,workers,cache As in [compare_instructions()].
#' @return A list with
#'   * `instructions`: the tuned bucking instructions (use them in [compare_instructions()] or [write_instructions()]);
#'   * `trace`: one row per iteration: `r`, `fg` (degree of fit), `value_orig` (value of the sample at
#'     the original prices), volumes and price changes;
#'   * `best_iter`: the iteration whose prices are used;
#'   * `assortments`: per assortment, logs, degree of fit and price volume before and after (all stems);
#'   * `totals`: value at the original prices and sawlog price volume of all stems, before and after;
#'   * `skipped`: assortments with too few logs; `n_stems`, `n_sample`;
#'   * `details`: target, shares, fit per diameter class and prices of every assortment.
#' @examples
#' f <- system.file("extdata", "inputs", "test_fixtures",
#'   "hpr_tuning_synthetic.hpr", package = "optBuck")
#' t1 <- tune_prices(f, max_iter = 3, workers = 1)   # the file's instruction and its own targets
#' t1$trace[, c("r", "fg", "value_orig")]
#' t1$assortments
#' write_instructions(t1$instructions, tempfile(fileext = ".pin"))$ok
#' # an even target instead of the file's: tune_prices(f, target = "even")
#' @export
tune_prices <- function(stems, instructions = NULL, assortments = NULL, target = c("own", "even", "longer"),
                          max_iter = 60L, species_map = NULL, workers = NULL, cache = TRUE) {
  target <- match.arg(target)
  if (length(max_iter) != 1L || is.na(max_iter) || max_iter < 1) stop("`max_iter` must be at least 1.", call. = FALSE)
  s <- .stems_arg(stems)
  smap <- .stem_species_map(s, species_map)
  sc <- if (!is.null(instructions)) .instructions_arg(instructions) else if (!is.null(s$path))
    .instructions_arg(.product_instructions(s$path, basename(s$path), smap), "stems") else if (s$type == "hpr")
    stop("Give the `instructions` to tune.", call. = FALSE) else default_instructions()
  defs <- sc$defs; pm <- pm_minimal(sc$pm)
  ids <- if (!is.null(assortments)) unique(.assortment_ids(defs, assortments))
  if (target != "own") {
    if (is.null(ids)) ids <- tuning_products(defs, pm)$product_id
    able <- intersect(ids, tuning_products(defs, pm)$product_id)
    for (id in able) {
      pm <- dist_apply_target(pm, id, if (target == "even") "neutral" else "long")
      defs <- dist_init_fields(defs, id)
    }
  }
  st <- tuning_sawlog_status(defs, pm)
  if (is.null(ids)) ids <- st$product_id[st$reason == "ok"]
  why <- ifelse(ids %in% st$product_id, .TUNE_REASONS[st$reason[match(ids, st$product_id)]], "not a sawlog assortment")
  bad <- is.na(match(ids, st$product_id[st$reason == "ok"]))
  if (length(ids) == 0L || any(bad)) {
    msg <- if (length(ids) == 0L)
      paste0(st$product_id, ": ", .TUNE_REASONS[st$reason], collapse = "; ")
    else paste0(ids[bad], ": ", why[bad], collapse = "; ")
    stop("Nothing to tune. ", msg, if (target == "own") ". (target = \"even\" or \"longer\" sets a target.)",
         call. = FALSE)
  }
  workers <- .workers(workers)
  run <- .instructions_run(list(defs = defs, pm = pm))
  on.exit(unlink(run$price_matrix_path), add = TRUE)
  job <- .stem_job(s, list(run), smap, workers, cache)
  products <- list(pd = run$products, lc = run$length_classes, pm = pm)
  r <- tuning_run(job, products, defs, ids, as.integer(max_iter), workers = workers)
  if (isTRUE(r$too_few))
    stop("Too few logs to tune: no assortment has ", TUNE_MIN_LOGS, " logs in a diameter class on these stems.",
         call. = FALSE)
  new <- pm
  for (k in r$used) new <- apply_grid_prices(list(pm = new), r$by[[k]]$grid, r$by[[k]]$Pb)$pm
  i <- match(r$ids, assortment_table_keys(defs))
  field <- function(f) unname(vapply(r$by[r$ids], function(x) as.numeric(x[[f]]), 0))
  table_ <- data.frame(ProductKey = r$ids, Name = as.character(defs$Name[i]), Species = as.character(defs$Species[i]),
                       tuned = r$ids %in% r$used, logs = unname(r$n_logs[r$ids]),
                       fit_before = field("fg_o"), fit_after = field("fg_t"),
                       price_volume_m3_before = field("vol_o"), price_volume_m3_after = field("vol_t"))
  before <- c(r$orig$value, r$orig$saw_vol); after <- c(r$tuned$value, r$tuned$saw_vol)
  list(instructions = .as_instructions(defs, new, if (!is.null(smap)) smap else sc$species_map),
       trace = r$trace, best_iter = r$best_iter, assortments = table_,
       totals = data.frame(measure = c("value_at_original_prices_nok", "sawlog_price_volume_m3"),
                           before = before, after = after, diff = after - before),
       skipped = r$skipped, n_stems = r$N, n_sample = r$n, details = r)
}
