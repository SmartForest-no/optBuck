# ==============================================================================
# audits/audit_41_example_hpr.R  (2026-12-02; replaces the audit of the anonymised extract)
#
# Purpose : The shipped synthetic files: inst/extdata/example.hpr (data-raw/make_example_hpr.R) and the test
#           fixtures in inst/extdata/inputs/test_fixtures/ (data-raw/make_test_fixtures.R).
#
# Checks  :
#  1.  The file exists and is at most 5,000,000 bytes
#  2.  The generator reproduces it byte-identically
#  3.  The generator reads no file
#  4.  No coordinates, serial numbers, contacts, contract numbers or harvest dates
#  5.  Neutral header values, one fixed fictitious date, country code 578
#  6.  The readers work; stem numbers; every product has a recorded log; grade changes; broken tops
#  7.  bucking_check(): yield index 0.90-0.95; demand fit for both sawlog products
#  8.  buck_hpr(); "Use stem grades" and "Cut at grade changes" have an effect
#  9.  Price tuning works on both sawlog products
# 10.  .pin and .hpr round trips
# 11.  Valid against the StanForD 2010 HarvestedProduction schema 3.1 (REVIEW when the schema is missing)
# 12.  No price matrix, demand matrix or product definition of the example or a fixture equals or is a
#      scaled copy of one in the private files, the earlier optBuck package's example included (REVIEW without them)
# 13.  No buyer, company, landowner, file-name or place word of the owner's files (private lists in
#      C:/optbuck_private/example_check/, REVIEW without them) in any tracked text file
# 14.  data-raw/make_test_fixtures.R reproduces every fixture byte-identically; no fixture generator reads a
#      private or real file
# 15.  No product name, ID, group, grade name or date of the example or a fixture is one of the private files',
#      apart from the generic words listed below (REVIEW without them)
#
# Verdict : PASS / ACCEPTED WITH REVIEW / FAIL (helpers_audit.R)
# Outputs : outputs/example_hpr/audit_41_example_hpr.{csv,txt}
# Usage   : Rscript audits/audit_41_example_hpr.R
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

out_dir <- path_output("example_hpr", root_dir = root_dir)
ensure_dir(out_dir)
audit_txt <- file.path(out_dir, "audit_41_example_hpr.txt")
audit_csv <- file.path(out_dir, "audit_41_example_hpr.csv")
init_audit_log(audit_txt)

E <- new.env(parent = emptyenv())
rec <- function(check, result, detail = "") record_check(E, check, result, detail, log_path = audit_txt)
PASS <- "PASS"; FAIL <- "FAIL"; REVIEW <- "REVIEW"
ok <- function(x) if (isTRUE(x)) PASS else FAIL
cat(paste(rep("=", 61), collapse = ""), "\n", file = audit_txt, append = TRUE)
cat("  Audit: the synthetic example file inst/extdata/example.hpr\n", file = audit_txt, append = TRUE)
cat(sprintf("  Run: %s\n", Sys.time()), file = audit_txt, append = TRUE)
cat(paste(rep("=", 61), collapse = ""), "\n", file = audit_txt, append = TRUE)

ex <- file.path(root_dir, "inst", "extdata", "example.hpr")
gen <- file.path(root_dir, "data-raw", "make_example_hpr.R")

# ---- 1 ------------------------------------------------------------------------------------------
size <- if (file.exists(ex)) file.size(ex) else NA_real_
rec("Check 01: example.hpr exists and is at most 5,000,000 bytes", ok(!is.na(size) && size <= 5e6), sprintf("%s bytes", format(size, big.mark = ",")))
if (is.na(size)) { write_audit_outputs(E$results, audit_csv, audit_txt); quit(save = "no", status = 0) }
bytes <- function(f) readBin(f, "raw", file.size(f))

# ---- 2 ------------------------------------------------------------------------------------------
tmp <- tempfile(fileext = ".hpr")
st_gen <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(gen), shQuote(tmp)), stdout = FALSE, stderr = FALSE)
same <- st_gen == 0L && file.exists(tmp) && identical(bytes(tmp), bytes(ex))
rec("Check 02: data-raw/make_example_hpr.R reproduces example.hpr byte-identically", ok(same),
    sprintf("exit status %s, %s bytes", st_gen, if (file.exists(tmp)) format(file.size(tmp), big.mark = ",") else "-"))
code <- readLines(gen, warn = FALSE, encoding = "UTF-8"); code <- code[!grepl("^\\s*#", code)]
reads <- grep("optbuck_private|read_hpr|read_pin|read_xml|readBin|readLines|read\\.csv|readRDS|load_all", code, value = TRUE)
rec("Check 03: the generator reads no file", ok(length(reads) == 0L), sprintf("lines that read: %d", length(reads)))

# ---- 4 ------------------------------------------------------------------------------------------
doc <- xml2::read_xml(ex, options = "HUGE"); xml2::xml_ns_strip(doc)
bad <- xml2::xml_find_all(doc, paste0("//*[self::StemCoordinates or self::Latitude or self::Longitude or self::Altitude or ",
  "self::CreationCoordinates or self::DefaultCoordinate or self::GeographicalRestriction or self::RestrictionPoint or ",
  "self::BaseMachineManufacturerID or self::RegistrationNumber or self::ContactInformation or self::ContractNumber or self::HarvestDate or @coordinateReferenceSystem]"))
rec("Check 04: no coordinates, serial numbers, contacts, contract numbers or harvest dates", ok(length(bad) == 0L), sprintf("elements: %d", length(bad)))
vals <- function(xp) unique(trimws(xml2::xml_text(xml2::xml_find_all(doc, xp))))
neutral <- c(
  vals("//SenderApplication") %in% "optBuck example", vals("//CountryCode") %in% "578",
  vals("//MachineKey") %in% "EXAMPLE", vals("//MachineUserID | //MachineOwnerID | //OperatorUserID | //ObjectUserID | //ObjectName") %in% "Example",
  !nzchar(vals("//MachineOwner | //LoggingContractor")),
  vals("//*[contains(local-name(), 'Date') and not(*)]") %in% "2000-01-01T00:00:00+00:00")
rec("Check 05: neutral header values, one fixed fictitious date, country code 578", ok(all(neutral)), sprintf("%d values, not neutral: %d", length(neutral), sum(!neutral)))

# ---- 6 ------------------------------------------------------------------------------------------
h  <- read_hpr(ex)
st <- read_hpr_stems(ex)
rl <- read_hpr_logs(ex, defs = h)
smap <- setNames(guess_hpr_species(h$species$name, h$species$user_id), h$species$key)
ck <- hpr_stem_checks(st, smap)
used <- unique(rl$logs$ProductKey[!rl$logs$waste])
keys <- vapply(h$products, function(p) p$key, "")
n_by <- table(factor(smap[st$stems$species_key], c("spruce", "pine", "none")))
rec("Check 06: readers work; 600-800 stems, spruce, pine and a few not used; every product has a recorded log; grade changes; broken tops",
    ok(isTRUE(h$ok) && isTRUE(st$ok) && isTRUE(rl$ok) && nrow(st$stems) >= 600 && nrow(st$stems) <= 800 &&
       all(n_by > 0) && n_by[["none"]] < 40 && all(keys %in% used) && any(st$gpos > 0) && ck$clean_counts[[1L]] > 0),
    sprintf("stems %d (spruce %d, pine %d, not used %d), logs %d, products %d, stems with a grade change %d", nrow(st$stems),
            n_by[["spruce"]], n_by[["pine"]], n_by[["none"]], nrow(rl$logs), length(keys), length(unique(st$gidx[st$gpos > 0]))))

# ---- 7 ------------------------------------------------------------------------------------------
cc <- bucking_check(ex)
kf <- if (isTRUE(cc$ok)) cc$key_figures else NULL
yi <- if (!is.null(kf)) kf$yield[1L] else NA_real_
rec("Check 07: bucking_check() works; yield index 0.90-0.95; demand fit for both sawlog products",
    ok(isTRUE(cc$ok) && is.finite(yi) && yi >= 0.90 && yi <= 0.95 && NROW(cc$length_dist$fg) == 2L),
    sprintf("stems %s, yield %.4f; per species %s", if (!is.null(kf)) kf$stems[1L] else NA, yi,
            if (!is.null(kf)) paste(sprintf("%s %.3f", kf$scope[-1L], kf$yield[-1L]), collapse = ", ") else ""))

# ---- 8 ------------------------------------------------------------------------------------------
r <- buck_hpr(ex)
sc <- hpr_instructions(ex)
pm <- pm_minimal(sc$pm); pr <- products_from_defs(sc$defs, pm)
pp <- tempfile(fileext = ".csv"); pm_export(pm, pp)
run_grades <- function(use, cut) {
  j <- prepare_hpr_stems_job(st, smap, price_matrix_path = pp, products = pr$pd, length_classes = pr$lc,
                             grade_opts = list(use_grades = use, cut_at_changes = cut, grade_files = list(spruce = 1L, pine = 1L)))
  sum(finish_job(j, buck_job(j))$selected_logs_all$value_nok)
}
v0 <- sum(r$selected_logs_all$value_nok); vu <- run_grades(TRUE, FALSE); vc <- run_grades(FALSE, TRUE)
rec("Check 08: buck_hpr() works; 'Use stem grades' and 'Cut at grade changes' each lower the value",
    ok(v0 > 0 && vu < v0 * 0.995 && vc < v0 * 0.995), sprintf("neither %.0f, use grades %.0f, cut at changes %.0f NOK", v0, vu, vc))

# ---- 9 ------------------------------------------------------------------------------------------
ids <- tuning_sawlog_status(sc$defs, pm); ids <- ids$product_id[ids$reason == "ok"]
job <- prepare_hpr_stems_job(st, smap, price_matrix_path = pp, products = pr$pd, length_classes = pr$lc)
hp <- setNames(lapply(ids, function(k) tuning_hpr_info(sc$defs, pm, k)), ids)
tn <- tune_prices_backend(job, list(pd = pr$pd, lc = pr$lc, pm = pm), ids, "real", n = length(job$pvs), seed = 1, max_iter = 8,
                  hpr = hp, early_stop = FALSE)
fg <- lapply(ids, function(k) tn$by_product[[k]]$fg)
rec("Check 09: price tuning works on both sawlog products (spruce and pine) and raises the degree of fit",
    ok(length(ids) == 2L && any(startsWith(ids, "spruce")) && any(startsWith(ids, "pine")) &&
       all(vapply(fg, function(f) any(is.finite(f)) && max(f, na.rm = TRUE) > f[1L] + 1, NA))),
    paste(sprintf("%s FG %.1f -> %.1f", ids, vapply(fg, `[`, 0, 1L), vapply(fg, max, 0, na.rm = TRUE)), collapse = "; "))

# ---- 10 -----------------------------------------------------------------------------------------
pin <- tempfile(fileext = ".pin"); w1 <- write_pin(sc, pin)
back <- hpr_instructions(pin, species_map = c(Spruce = "spruce", Pine = "pine", "EX-GRAN" = "spruce", "EX-FURU" = "pine"))
price_set <- function(s) { p <- pm_prices(s$pm); sort(paste(p$ProductKey, p$LengthClass_dm, p$PriceDiameterClass_cm, p$PriceNOKperM3)) }
same_pin <- isTRUE(w1$ok) && isTRUE(back$ok) && identical(price_set(sc), price_set(back))
out <- tempfile(fileext = ".hpr"); w2 <- write_hpr(r, ex, out, instructions = sc)
l2 <- read_hpr_logs(out); h2 <- read_hpr(out)
n_sel <- nrow(r$selected_logs_all)                      # commercial logs; gaps between them are written as unclassified logs
commercial <- function(x) x[!grepl("_waste ", x)]       # (the export writes a flat waste price as a one-class matrix)
same_hpr <- isTRUE(w2$ok) && isTRUE(h2$ok) && sum(!l2$logs$waste) == n_sel && nrow(l2$logs) == n_sel + w2$gap_logs &&
  identical(commercial(price_set(sc)), commercial(price_set(hpr_instructions(out))))
rec("Check 10: .pin and .hpr round trips keep the prices and the simulated logs", ok(same_pin && same_hpr),
    sprintf("pin %s, hpr %s (%d selected logs, %d read back, %d of them gap logs)", same_pin, same_hpr, n_sel, nrow(l2$logs), w2$gap_logs))

# ---- 11 -----------------------------------------------------------------------------------------
xsd <- "C:/optbuck_private/stanford_xsd/v31/HarvestedProduction_V3p1.xsd"
if (file.exists(xsd)) {
  v <- xml2::xml_validate(xml2::read_xml(ex, options = "HUGE"), xml2::read_xml(xsd))
  rec("Check 11: valid against the StanForD 2010 HarvestedProduction schema 3.1", ok(isTRUE(v)), sprintf("errors: %d", length(attr(v, "errors"))))
} else {
  rec("Check 11: valid against the StanForD 2010 HarvestedProduction schema 3.1", REVIEW, "the schema is not on this machine (C:/optbuck_private/stanford_xsd/): skipped")
}

# ---- 12 -----------------------------------------------------------------------------------------
# No price matrix, demand matrix or product definition of the example equals, or is a scaled copy of, one in the private files.
pf <- c(list.files("C:/optbuck_private/hpr", pattern = "\\.hpr$", full.names = TRUE),
        list.files("C:/optbuck_private/pin", pattern = "\\.pin$", full.names = TRUE, recursive = TRUE, ignore.case = TRUE))
pf <- c(pf, Filter(file.exists, "C:/optbuck_private/optBuck_old/inst/extdata/example.hpr"))   # the source of the former fixtures
fx_dir <- file.path(root_dir, "inst", "extdata", "inputs", "test_fixtures")
fx <- sort(list.files(fx_dir, full.names = TRUE))
c12 <- "Check 12: no price matrix, demand matrix or product definition of the example or a fixture equals or is a scaled copy of one in the private files"
if (length(pf)) {
  mat <- function(p, col) {
    c <- p$cells[!is.na(p$cells$d_mm) & !is.na(p$cells$l_cm), ]
    if (!nrow(c)) return(NULL)
    tapply(c[[col]], list(c$d_mm, c$l_cm), function(x) x[1L])
  }
  mine <- c(h$products, unlist(lapply(fx, function(f) { q <- read_product_file(f, basename(f)); if (isTRUE(q$ok)) unname(q$products) else list() }), recursive = FALSE))
  mine <- mine[!duplicated(lapply(mine, function(p) list(p$cells, p$dia_classes, p$len_classes)))]
  theirs <- unlist(lapply(pf, function(f) { q <- read_product_file(f, basename(f)); if (isTRUE(q$ok)) unname(q$products) else list() }), recursive = FALSE)
  # a scaled copy: some block of the private matrix, the size of ours, is ours times one factor (within the rounding to 5)
  scaled_block <- function(a, b) {
    nr <- min(nrow(a), nrow(b)); nc <- min(ncol(a), ncol(b))
    if (nrow(a) == 1L) {                                   # a one-row price list (pulpwood): the same row with 3+ different prices
      r <- a[1L, ]; if (length(unique(r)) < 3L || ncol(b) < length(r)) return(FALSE)
      return(any(vapply(seq_len(nrow(b)), function(i) any(vapply(0:(ncol(b) - length(r)), function(j)
        isTRUE(all(b[i, j + seq_along(r)] == r)), NA)), NA)))
    }
    if (nr < 2L || nc < 2L || nr * nc < 6L) return(FALSE)
    a <- a[seq_len(nr), seq_len(nc), drop = FALSE]
    for (i in 0:(nrow(b) - nr)) for (j in 0:(ncol(b) - nc)) {
      s <- b[i + seq_len(nr), j + seq_len(nc), drop = FALSE]
      u <- is.finite(a) & is.finite(s) & a > 0 & s > 0
      if (sum(u) < 6L || length(unique(a[u])) < 3L) next
      k <- sum(a[u] * s[u]) / sum(s[u]^2)
      # rounding allowance: to 5 on prices of several hundred (2.5), to whole numbers on small ones (0.5)
      if (max(abs(a[u] - k * s[u])) <= min(2.5, max(0.5, 0.005 * mean(a[u])))) return(TRUE)
    }
    FALSE
  }
  rows_of <- function(m) if (is.null(m)) character(0) else
    unlist(lapply(seq_len(nrow(m)), function(i) { r <- m[i, ]; r <- r[is.finite(r) & r > 0]; if (length(r) >= 4L) paste(round(r, 1), collapse = ",") }))
  # Single values are not compared: round prices and whole percent occur in every price list.
  hit_price <- hit_dist <- hit_def <- 0L
  their_dist <- unique(unlist(lapply(theirs, function(p) rows_of(mat(p, "dist")))))
  def_id <- function(p) paste(paste(p$dia_classes, collapse = ","), paste(p$len_classes, collapse = ","))
  for (p in mine) {
    a <- mat(p, "price")
    hit_price <- hit_price + sum(vapply(theirs, function(q) { b <- mat(q, "price"); !is.null(b) && scaled_block(a, b) }, NA))
    hit_dist <- hit_dist + sum(rows_of(mat(p, "dist")) %in% their_dist)
    hit_def <- hit_def + sum(vapply(theirs, function(q) identical(def_id(p), def_id(q)), NA))
  }
  rec(c12, ok(length(theirs) > 0L && length(mine) > 20L && hit_price == 0L && hit_dist == 0L && hit_def == 0L),
      sprintf("%d products against %d of %d private files: scaled or equal price blocks %d, equal demand rows %d, equal class definitions %d",
              length(mine), length(theirs), length(pf), hit_price, hit_dist, hit_def))
} else rec(c12, REVIEW, "the private files are not on this machine: skipped")

# ---- 14 -----------------------------------------------------------------------------------------
tmpd <- tempfile("fixtures"); dir.create(tmpd)
st14 <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(file.path(root_dir, "data-raw", "make_test_fixtures.R")), shQuote(tmpd)), stdout = FALSE, stderr = FALSE)
made <- sort(list.files(tmpd))
differ <- basename(fx)[!vapply(basename(fx), function(n) n %in% made && identical(bytes(file.path(tmpd, n)), bytes(file.path(fx_dir, n))), NA)]
gens <- list.files(file.path(root_dir, "data-raw"), pattern = "^make_.*[.]R$", full.names = TRUE)
gcode <- unlist(lapply(gens, function(f) { x <- readLines(f, warn = FALSE, encoding = "UTF-8"); x[!grepl("^\\s*#", x)] }))
priv_reads <- grep("optbuck_private|private_hpr|commandArgs\\(TRUE\\)\\[1", gcode, value = TRUE)
rec("Check 14: data-raw/make_test_fixtures.R reproduces every fixture byte-identically; no generator reads a private or real file",
    ok(st14 == 0L && length(fx) > 0L && identical(made, basename(fx)) && length(differ) == 0L && length(priv_reads) == 0L),
    sprintf("%d fixtures, %d rebuilt, differ: %s | generator lines reading private files: %d", length(fx), length(made),
            if (length(differ)) paste(differ, collapse = ", ") else "none", length(priv_reads)))
unlink(tmpd, recursive = TRUE)

# ---- 15 -----------------------------------------------------------------------------------------
c15 <- "Check 15: no product name, ID, group, grade name or date of the example or a fixture is one of the private files' (generic words apart)"
if (length(pf)) {
  head_text <- function(f) {
    b <- if (grepl("[.]pin$", f, ignore.case = TRUE)) .hpr_read_clean(f) else .hpr_clean_bytes(.hpr_prefix(f)$bytes)
    x <- rawToChar(b); Encoding(x) <- "bytes"; x
  }
  TAGS <- paste0("ProductName|ProductUserID|SpeciesGroupUserID|SpeciesGroupName|GradeName|ProductGroupName|BusinessName|BusinessID|",
                 "ProductInfo|CreationDate|ModificationDate|SenderApplication|ProductKey|SpeciesGroupKey|CountryCode|ObjectName")
  vals <- function(x) {
    m <- regmatches(x, gregexpr(sprintf("<(%s)(\\s[^>]*)?>[^<]+<", TAGS), x, perl = TRUE, useBytes = TRUE))[[1L]]
    v <- trimws(sub("^<[^>]*>([^<]*)<$", "\\1", m, useBytes = TRUE)); Encoding(v) <- "UTF-8"
    unique(paste(sub("^<([A-Za-z]+).*$", "\\1", m, useBytes = TRUE), v, sep = "="))
  }
  # Words every Norwegian file uses, the StanForD key of the unclassified product, and Norway's country code.
  GENERIC <- c("SpeciesGroupName=Gran", "SpeciesGroupName=Furu", "SpeciesGroupName=Spruce", "ProductGroupName=T\u00f8mmer",
               "ProductGroupName=Massevirke", "ProductKey=999999", "ProductName=Unclassified", "CountryCode=578")
  theirs_v <- unique(unlist(lapply(pf, function(f) vals(head_text(f)))))
  mine_v <- unlist(lapply(c(ex, fx), function(f) { x <- readChar(f, file.size(f), useBytes = TRUE); Encoding(x) <- "bytes"; vals(x) }))
  hit <- setdiff(intersect(unique(mine_v), theirs_v), GENERIC)
  rec(c15, ok(length(theirs_v) > 0L && length(hit) == 0L),
      sprintf("%d distinct values against %d in the private files; shared beyond the generic words: %d", length(unique(mine_v)), length(theirs_v), length(hit)))
} else rec(c15, REVIEW, "the private files are not on this machine: skipped")

# ---- 13 -----------------------------------------------------------------------------------------
# No buyer, company, landowner, file-name or place word of the original files in any tracked text file. The words are in private files
# (name_map.csv: tokens; product_name_map.csv: the old product names); the repository does not hold them.
priv <- "C:/optbuck_private/example_check"
nm_f <- file.path(priv, "name_map.csv"); pm_f <- file.path(priv, "product_name_map.csv")
if (file.exists(nm_f) && file.exists(pm_f)) {
  nmap <- utils::read.csv(nm_f, encoding = "UTF-8", stringsAsFactors = FALSE, na.strings = character(0))
  pmap <- utils::read.csv(pm_f, encoding = "UTF-8", stringsAsFactors = FALSE, na.strings = character(0))
  words <- unique(c(nmap$token, unlist(strsplit(nmap$token, "_")),
                    unlist(strsplit(pmap$orig_name[pmap$orig_name != pmap$new_name], " - | ")),   # words of the old names ...
                    pmap$orig_uid[pmap$orig_uid != pmap$new_uid]))
  # ... but only the words that are not in the new names or in the generic type words
  generic <- unique(c(unlist(strsplit(pmap$new_name, " - | ")), unlist(strsplit(pmap$new_uid, "_")), "Sag", "Små", "Laft", "-", "21"))
  words <- setdiff(words, generic)
  words <- words[nchar(words) >= 2L & (!grepl("^[0-9_]+$", words) | nchar(words) >= 8L)]   # short numbers occur everywhere as data
  tracked <- tryCatch(system2("git", c("-c", "safe.directory=*", "-C", shQuote(root_dir), "ls-files"), stdout = TRUE, stderr = FALSE),
                      error = function(e) character(0), warning = function(w) character(0))
  tracked <- tracked[!grepl("\\.(rds|png|jpe?g|ttf|woff2?|xlsx|parquet|zip|gz|pdf|ico|svg)$", tracked, ignore.case = TRUE)]
  hits <- list()
  for (f in tracked) {
    p <- file.path(root_dir, f); if (!file.exists(p)) next
    b <- readBin(p, "raw", file.size(p)); if (any(b == as.raw(0))) next
    x <- rawToChar(b); Encoding(x) <- "UTF-8"; if (!validUTF8(x)) next
    for (w in words) {
      pat <- paste0("(?<![\\p{L}\\p{N}])", gsub("([.()])", "\\\\\\1", w), "(?![\\p{L}\\p{N}])")
      # short words are matched in their exact case (the lower case "ns" is a function name part)
      if (grepl(pat, x, perl = TRUE, ignore.case = nchar(w) >= 3L)) hits[[length(hits) + 1L]] <- c(f, match(w, words))
    }
  }
  rec("Check 13: no buyer, company, landowner, file-name or place word of the original files in any tracked text file",
      ok(length(hits) == 0L), sprintf("%d words searched in %d tracked files; files with a hit: %d%s", length(words), length(tracked),
                                       length(unique(vapply(hits, `[`, "", 1L))),
                                       if (length(hits)) paste0(" (", paste(utils::head(unique(vapply(hits, `[`, "", 1L)), 6L), collapse = ", "), ")") else ""))
} else {
  rec("Check 13: no buyer, company, landowner, file-name or place word of the original files in any tracked text file", REVIEW,
      "the private word lists are not on this machine (C:/optbuck_private/example_check/): skipped")
}

write_audit_outputs(E$results, audit_csv, audit_txt)
cat("Audit 41 complete.\n")
