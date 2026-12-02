# ==============================================================================
# audits/audit_25_hpr_import.R
#
# Purpose : Import from .hpr, Phase A (2026-10-20): R/helpers_hpr.R reads a
#           StanForD 2010 .hpr file (species groups, products, price matrices,
#           permitted grades) and turns it into a scenario (assortment table
#           and prices). Runs on inputs/test_fixtures/hpr_example_synthetic.hpr
#           (invented species groups, products and prices;
#           data-raw/make_hpr_test_fixture.R) and on small broken variants of it.
#
# Checks  :
#  1.  Reading: 4 species groups (21 Furu, 22 Gran, 23 Lauv, 24 Flis; best
#      grade 1), 8 classified products (999999 skipped), read from the part
#      before the first stem; stems are not read
#  2.  Product definitions as in the file (limits, classes, volume method,
#      grades, cells, forbidden cells) for all 8 products
#  3.  Species guess: Furu pine, Gran spruce, Lauv and Flis not used; also
#      "Gran tynning", "Tall", user ID only, and a mixed "Furu/Gran" name
#  4.  Grades no longer untick products (2026-10-28): Gran energi (grade 6
#      only) is ticked by default; a product without permitted grades is kept.
#      Invented groups: reference grades =
#      the most commonly permitted (ties kept), else StartGrade, else none;
#      a sawlog-group product with only grade 8 is unticked (no exemption)
#  5.  Mapping: 6 assortments + Waste per species; min top from
#      DiameterMINTop (15, 14.6), max top from DiameterClassMAX (48), max butt
#      from DiameterMAXButt (62); top position 10; volume methods; types;
#      price lengths only for Furu sagtømmer; the scenario passes
#      check_price_set()
#  6.  Lengths round up to whole dm (346 -> 35 ... 524 -> 53; 325 -> 33); a
#      class without a whole-dm length below the next class is dropped
#  7.  Forbidden cells are empty: Furu sagtømmer has no 13 or 14 cm row and
#      no 39/44 dm cells below 22 cm; every other cell has the file's price;
#      whole-cm rows take the largest class at or below them (21 cm -> 195 mm,
#      22 cm -> 213 mm; 14 cm -> 146 mm for Gran sagtømmer)
#  8.  Price length: a 36 dm Furu sagtømmer candidate has the Top volume of
#      358 cm, not 360; other products and the base products use the cut
#      length; base LengthClasses get no PriceLength_cm column
#  9.  Errors: not XML, wrong root, another message type, diameter unit cm,
#      no Machine, duplicate product key, no species groups, no products, no
#      species group mapped
# 10.  Warnings: unknown species group, over-bark diameters, over-bark price
#      volume, unsupported volume method (an invented one; solid volume
#      used), volume top
#      position differs, length margins; two groups as one species with a
#      renamed duplicate are noted in info only (no warning)
# 11.  Run (100-tree list) with the imported scenario: every product used,
#      logs inside their limits and lengths, no forbidden cell chosen, price
#      volumes of Furu sagtømmer on the class lower limit, no
#      coordinate-like columns in any result table
# 12.  Scenario file round trip keeps the price lengths; a scenario without
#      them differs, and a comparison prices Furu sagtømmer on 358 cm in
#      A and 360 cm in B (separate candidate passes)
# 13.  A fully forbidden inner diameter class (all 135 mm cells of Gran
#      massevirke) stays as empty rows 14-17 cm: imported (noted in info, not shown),
#      valid, kept by the scenario xlsx and long CSV round trips and by a grid
#      edit elsewhere, and never chosen in a run (chosen without it)
# 14.  Large files: only the part before the first stem record is parsed;
#      a stem before the products makes it read the whole file; "<Stem>"
#      inside a biomass function is not a stem; .hpr.gz and .hpr in a .zip
#      give the same definitions; a zip without an .hpr is an error
# 15.  Import message: the fixture import shows no warnings (rounding,
#      whole-cm classes, the mm volume diameter and forbidden cells are info);
#      a skipped product, a dropped length class and a replaced volume
#      method are warnings
# 16.  Imported Mid product (2026-10-21): Furu sagtømmer switched to
#      VolumeDiameterCategory Mid imports as Mid without a warning (keeps its
#      price lengths); a 37 dm candidate is priced on the under-bark diameter
#      at the middle of the cut log over 358 cm, price class from the top;
#      a run with the scenario chooses it
#
# Verdict : PASS / FAIL (helpers_audit.R)
#
# Outputs :
#   outputs/hpr_import/audit_25_hpr_import.csv
#   outputs/hpr_import/audit_25_hpr_import.txt
#
# Usage   : Rscript audits/audit_25_hpr_import.R
# ==============================================================================

root_dir <- local({
  # OPTBUCK_ROOT -> walk up from getwd() -> stop()
  is_root <- function(d) file.exists(file.path(d, "R", "helpers_paths.R"))
  env <- Sys.getenv("OPTBUCK_ROOT", unset = "")
  if (nzchar(env)) {
    d <- normalizePath(env, winslash = "/", mustWork = FALSE)
    if (!is_root(d))
      stop("Project root '", d, "' (from OPTBUCK_ROOT) does not contain ",
           "R/helpers_paths.R.", call. = FALSE)
  } else {
    d <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
    while (!is_root(d) && dirname(d) != d) d <- dirname(d)
    if (!is_root(d))
      stop("Cannot locate the project root: set OPTBUCK_ROOT, or run from ",
           "inside the project directory.", call. = FALSE)
  }
  d
})
Sys.setenv(OPTBUCK_ROOT = root_dir)

suppressMessages(pkgload::load_all(root_dir, quiet = TRUE))   # the package (R/, inst/)
source(file.path(root_dir, "audits", "helpers_audit.R"))

source(file.path(root_dir, "scripts", "performance_tree_lists.R"))

out_dir <- path_output("hpr_import", root_dir = root_dir)
ensure_dir(out_dir)
audit_txt <- file.path(out_dir, "audit_25_hpr_import.txt")
audit_csv <- file.path(out_dir, "audit_25_hpr_import.csv")
init_audit_log(audit_txt)

E <- new.env(parent = emptyenv())
rec <- function(check, result, detail = "")
  record_check(E, check, result, detail, log_path = audit_txt)
PASS <- "PASS"; FAIL <- "FAIL"
ok <- function(x) if (isTRUE(x)) PASS else FAIL
section <- function(title) {
  cat(sprintf("\n--- %s ---\n", title), file = audit_txt, append = TRUE)
  cat(sprintf("\n--- %s ---\n", title))
}
cat(paste(rep("=", 61), collapse = ""), "\n", file = audit_txt, append = TRUE)
cat("  Audit: import from .hpr (Phase A)\n", file = audit_txt, append = TRUE)
cat(sprintf("  Run: %s\n", Sys.time()), file = audit_txt, append = TRUE)
cat(paste(rep("=", 61), collapse = ""), "\n", file = audit_txt, append = TRUE)

FIXTURE <- file.path(root_dir, "inst", "extdata", "inputs", "test_fixtures", "hpr_example_synthetic.hpr")
fx <- readLines(FIXTURE, warn = FALSE, encoding = "UTF-8")
# A broken variant of the fixture: `edit` takes and returns its lines.
variant <- function(edit) {
  f <- tempfile(fileext = ".hpr")
  writeLines(edit(fx), f, useBytes = TRUE)
  f
}
# Replace the first match of `pattern` in the lines (fixed = TRUE).
sub1 <- function(lines, pattern, repl) {
  i <- grep(pattern, lines, fixed = TRUE)[1L]
  lines[i] <- sub(pattern, repl, lines[i], fixed = TRUE)
  lines
}
# The lines of product `key`'s ProductDefinition block.
prod_lines <- function(lines, key) {
  s <- grep(sprintf("<ProductKey>%s</ProductKey>", key), lines, fixed = TRUE)[1L]
  e <- s + grep("</ProductDefinition>", lines[s:length(lines)], fixed = TRUE)[1L] - 1L
  s:e
}
# Edit within product `key`'s block only.
in_prod <- function(lines, key, pattern, repl, all = FALSE) {
  r <- prod_lines(lines, key)
  b <- lines[r]
  if (all) b <- gsub(pattern, repl, b, fixed = TRUE)
  else { i <- grep(pattern, b, fixed = TRUE)[1L]; b[i] <- sub(pattern, repl, b[i], fixed = TRUE) }
  lines[r] <- b
  lines
}

h <- read_hpr(FIXTURE)
sp_map <- setNames(guess_hpr_species(h$species$name, h$species$user_id), h$species$key)
base_defs <- defs_from_products(load_products(root_dir))
r <- hpr_to_scenario(h, sp_map, base_defs = base_defs)
keys <- assortment_table_keys(r$defs)
K_PINE_SAW <- "pine_furu_sagtommer"
K_SPR <- keys[startsWith(keys, "spruce_gran_sagt")]


# ==============================================================================
section("01. Reading")
pk <- names(h$products)
ok1 <- isTRUE(h$ok) && identical(h$species$key, c("21", "22", "23", "24")) &&
  identical(h$species$name, c("Furu", "Gran", "Lauv", "Flis")) &&
  all(h$species$best_grade == 1) &&
  setequal(pk, c("5101", "5102", "5201", "5202", "5203", "5204", "5301", "5401")) &&
  is.null(h$stems) && identical(h$header$read, "prefix")
rec("Check 01: Species groups and classified products, read from the part before the first stem",
    ok(ok1), sprintf("ok %s | groups %s | best grades %s | products %s | read %s (%s of %s MB), stems not read %s",
                     isTRUE(h$ok), paste(h$species$key, h$species$name, collapse = ", "),
                     paste(h$species$best_grade, collapse = ","), paste(pk, collapse = ","),
                     h$header$read, h$header$mb_read, h$header$mb_file, is.null(h$stems)))


# ==============================================================================
section("02. Product definitions")
# key, min top, max top (class MAX), max butt, top position, length classes,
# length MAX, volume method, grades, cells, forbidden cells.
PULP_L <- c(310, 350, 380, 410, 440, 470, 500)
SOLID <- "All diameters (solid volume)"
exp2 <- list(
  "5101" = list(150, 480, 620, 10, c(346, 358, 374, 386, 400, 434, 464, 494, 524), 539, "Top", 2:3, 90, 27),
  "5102" = list(45, 680, 690, 0, PULP_L, 530, SOLID, 2:5, 28, 0),
  "5201" = list(45, 680, 690, 0, PULP_L, 510, SOLID, 2:5, 28, 0),
  "5202" = list(45, 680, 690, 0, 280, 290, SOLID, 6, 8, 0),
  "5203" = list(110, 228, 320, 0, 325, 335, SOLID, 2:3, 6, 0),
  "5204" = list(146, 590, 640, 10, c(360, 420, 480, 540), 555, "Calculated Norwegian mid", 2:3, 52, 0),
  "5301" = list(55, 880, 890, 0, c(310, 350, 380, 410, 440, 470, 500, 530), 545, SOLID, 1:6, 48, 0),
  "5401" = list(55, 680, 720, 0, c(350, 380, 410, 440, 470, 500, 530), 565, SOLID, 1:6, 42, 0))
bad2 <- character(0)
for (k in names(exp2)) {
  p <- h$products[[k]]; e <- exp2[[k]]
  got <- list(p$min_top, p$dia_class_max, p$max_butt, p$top_pos, p$len_classes, p$len_class_max,
              p$volume_method, sort(p$grades), nrow(p$cells), sum(p$cells$criteria == HPR_FORBIDDEN))
  same <- mapply(function(a, b) isTRUE(all.equal(as.numeric(a), as.numeric(b))) || identical(a, b), got, e)
  if (!all(same)) bad2 <- c(bad2, sprintf("%s (field %s)", k, paste(which(!same), collapse = ",")))
}
rec("Check 02: Product definitions as in the file (8 products)",
    ok(length(bad2) == 0L), if (length(bad2)) paste("differ:", paste(bad2, collapse = "; "))
                            else "limits, classes, volume methods, grades, cells and forbidden cells all as in the file")


# ==============================================================================
section("03. Species guess")
g3 <- guess_hpr_species(c("Furu", "Gran", "Lauv", "Flis", "Gran tynning", "Tall", "X", "Furu/Gran blanding"),
                        c("EX1_Furu", "EX2_Gran", "EX3_Lauv", "EX4_Flis", NA, NA, "SE_gran", NA))
exp3 <- c("pine", "spruce", "none", "none", "spruce", "pine", "spruce", "none")
rec("Check 03: Species guessed from group names and user IDs",
    ok(identical(g3, exp3)), sprintf("Furu, Gran, Lauv, Flis, 'Gran tynning', 'Tall', user ID 'SE_gran', 'Furu/Gran blanding' -> %s",
                                     paste(g3, collapse = ", ")))


# ==============================================================================
section("04. Grade filter")
tab <- hpr_product_table(h, sp_map)
off <- tab$key[!tab$default & tab$species != "none"]
h4 <- h; h4$products[["5202"]]$grades <- NULL
tab4 <- hpr_product_table(h4, sp_map)
# The rule on invented groups (decided 2026-10-22): reference grades = the
# grade(s) permitted by the most products of the group (ties kept), else
# StartGrade, else the lowest grade; no exemption by product group or name.
gp <- function(key, sp, grades, group = "Massevirke")
  list(key = key, name = key, group = group, species_keys = sp, grades = grades)
h4s <- list(
  species = data.frame(key = c("1", "2", "3", "4"), best_grade = c(1, 1, 1, NA),
                       start_grade = c(2, 2, 3, NA), stringsAsFactors = FALSE),
  products = list(
    gp("saw_mode",  "1", 2, "Tømmer"),          # a sawlog permitting only the mode grade 2
    gp("saw_mode2", "1", 2, "Tømmer"),
    gp("pulp_wide", "1", c(1, 2, 3)),
    gp("special",   "1", 8, "Tømmer"),          # special order: a sawlog group, grade 8 only
    gp("energy",    "1", 5),                    # energy wood, grade 5 only
    gp("no_grades", "1", NULL),
    gp("tie_a", "2", c(1, 2)), gp("tie_b", "2", c(3, 4)),   # a tie: every grade counts once
    gp("start_only", "3", NULL)))                            # group 3: no product lists grades
ref4 <- hpr_reference_grades(h4s)
ok_of <- vapply(h4s$products, function(p) as.character(hpr_grade_ok(p, ref4)), "")
names(ok_of) <- vapply(h4s$products, `[[`, "", "key")
exp_ok <- c(saw_mode = "TRUE", saw_mode2 = "TRUE", pulp_wide = "TRUE", special = "FALSE",
            energy = "FALSE", no_grades = NA, tie_a = "TRUE", tie_b = "TRUE", start_only = NA)
ok_ref <- identical(ref4[["1"]], 2) && identical(ref4[["2"]], c(1, 2, 3, 4)) &&
  identical(ref4[["3"]], 3) && identical(ref4[["4"]], numeric(0))
ok4 <- length(off) == 0L && isTRUE(tab$default[tab$key == "5202"]) && !nzchar(tab$reason[tab$key == "5202"]) &&
  identical(tab$grade_ok[tab$key == "5202"], FALSE) &&
  isTRUE(tab4$default[tab4$key == "5202"]) && is.na(tab4$grade_ok[tab4$key == "5202"]) &&
  ok_ref && identical(ok_of, exp_ok)
rec("Check 04: Grades no longer untick products (2026-10-28); reference grades (most commonly permitted, ties kept, else StartGrade, else none) and which products permit them",
    ok(ok4), sprintf("fixture: unticked (mapped species) %s; Gran energi (grade 6 only) ticked %s, no reason; without permitted grades kept %s | invented groups: reference grades %s | permits one: %s",
                     paste(off, collapse = ","),
                     isTRUE(tab$default[tab$key == "5202"]),
                     isTRUE(tab4$default[tab4$key == "5202"]),
                     paste(names(ref4), vapply(ref4, function(x) paste(x, collapse = "/"), ""), sep = ":", collapse = ", "),
                     paste(names(ok_of), ok_of, sep = "=", collapse = ", ")))


# ==============================================================================
section("05. Mapping onto the assortment table")
d5 <- r$defs; row <- function(k) d5[keys == k, , drop = FALSE]
exp_keys <- c(K_PINE_SAW, "pine_furu_massevirke", "spruce_gran_massevirke", "spruce_gran_energi", "spruce_gran_kubb", K_SPR,
              "pine_waste", "spruce_waste")
ps <- row(K_PINE_SAW); spr <- row(K_SPR)
ok5 <- isTRUE(r$ok) && setequal(keys, exp_keys) && length(K_SPR) == 1L &&
  ps$MinTopDiameter_cm == 15 && ps$MaxTopDiameter_cm == 48 && ps$MaxButtDiameter_cm == 62 &&
  ps$DiameterTopPosition_cm == 10 && ps$VolumeDiameterCategory == "Top cylinder" && ps$Type == "sawlog" &&
  spr$MinTopDiameter_cm == 14.6 && spr$VolumeDiameterCategory == "Calculated Norwegian mid" &&
  row("spruce_gran_massevirke")$Type == "pulpwood" && row("spruce_gran_kubb")$Type == "sawlog" &&
  all(d5$Type[d5$Name == "Waste"] == "waste") &&
  identical(which(!is.na(d5$PriceLengths_cm)), which(keys == K_PINE_SAW)) &&
  all(d5$PriceType[d5$Name != "Waste"] == "matrix") && isTRUE(check_price_set(d5, r$pm)$ok)
rec("Check 05: Assortments, limits, volume methods, types and price lengths; the scenario is valid",
    ok(ok5), sprintf("keys %s | pine sawlog top %g-%g, butt <= %g, top position %g, %s | SPR min top %g, %s | price lengths on: %s | valid %s",
                     paste(keys, collapse = ","), ps$MinTopDiameter_cm, ps$MaxTopDiameter_cm,
                     ps$MaxButtDiameter_cm, ps$DiameterTopPosition_cm, ps$VolumeDiameterCategory,
                     spr$MinTopDiameter_cm, spr$VolumeDiameterCategory,
                     paste(keys[!is.na(d5$PriceLengths_cm)], collapse = ","),
                     isTRUE(check_price_set(d5, r$pm)$ok)))


# ==============================================================================
section("06. Lengths round up")
cols <- function(pm, k) sort(unique(pm$LengthClass_dm[pm$ProductKey == k & !is.na(pm$LengthClass_dm)]))
c_ps <- cols(r$pm, K_PINE_SAW); c_kubb <- cols(r$pm, "spruce_gran_kubb")
# Narrow class: Gran kubb gets a 321 cm class before its 325 cm class.
f6 <- variant(function(l) in_prod(l, "5203", 'lengthClassLowerLimit="325"', 'lengthClassLowerLimit="321"'))
l6 <- readLines(f6, warn = FALSE)
# add back a 325 column: duplicate the 321 items as 325
it <- grep('lengthClassLowerLimit="321"', l6, fixed = TRUE)
dup <- unlist(lapply(it, function(i) {
  e <- i + grep("</ProductMatrixItem>", l6[i:length(l6)], fixed = TRUE)[1L] - 1L
  sub('lengthClassLowerLimit="321"', 'lengthClassLowerLimit="325"', l6[i:e], fixed = TRUE)
}))
last <- max(it); last_e <- last + grep("</ProductMatrixItem>", l6[last:length(l6)], fixed = TRUE)[1L] - 1L
l6 <- append(l6, dup, after = last_e); writeLines(l6, f6, useBytes = TRUE)
r6 <- hpr_to_scenario(read_hpr(f6), sp_map, base_defs = base_defs)
w6 <- grep("kubb.*321 cm dropped", r6$warnings, value = TRUE)
ok6 <- identical(c_ps, c(35L, 36L, 38L, 39L, 40L, 44L, 47L, 50L, 53L)) && identical(c_kubb, 33L) &&
  isTRUE(r6$ok) && length(w6) == 1L && identical(cols(r6$pm, "spruce_gran_kubb"), 33L)
rec("Check 06: Length classes round up to whole dm; a class without a whole-dm length is dropped",
    ok(ok6), sprintf("Furu sagtømmer %s dm | kubb %s dm | 321+325 cm classes: '%s', columns %s",
                     paste(c_ps, collapse = ","), paste(c_kubb, collapse = ","),
                     paste(w6, collapse = ""), paste(cols(r6$pm, "spruce_gran_kubb"), collapse = ",")))


# ==============================================================================
section("07. Forbidden cells and diameter rows")
g7 <- pm_to_grid(r$pm, K_PINE_SAW)
cell <- function(g, d, l) g[as.character(d), as.character(l)]
p_hpr <- h$products[["5101"]]$cells
hp <- function(d, l) p_hpr$price[p_hpr$d_mm == d & p_hpr$l_cm == l]
# Every cell: forbidden in the file <-> empty; otherwise the file's price.
L7 <- c(346, 358, 374, 386, 400, 434, 464, 494, 524); dm7 <- ceiling(L7 / 10)
D7 <- sort(unique(p_hpr$d_mm[p_hpr$criteria != HPR_FORBIDDEN]))
bad7 <- 0L; n_empty <- 0L
for (cc in as.integer(rownames(g7))) for (j in seq_along(L7)) {
  cls <- max(D7[D7 <= cc * 10])
  forb <- p_hpr$criteria[p_hpr$d_mm == cls & p_hpr$l_cm == L7[j]] == HPR_FORBIDDEN
  v <- cell(g7, cc, dm7[j])
  if (forb) { n_empty <- n_empty + 1L; if (!is.na(v)) bad7 <- bad7 + 1L }
  else if (!isTRUE(v == hp(cls, L7[j]))) bad7 <- bad7 + 1L
}
g_spr <- pm_to_grid(r$pm, K_SPR)
ok7 <- !any(c("13", "14") %in% rownames(g7)) && min(as.integer(rownames(g7))) == 15L &&
  max(as.integer(rownames(g7))) == 32L && bad7 == 0L &&
  all(is.na(g7[as.character(15:21), c("39", "44")])) &&
  cell(g7, 21, 35) == hp(195, 346) && cell(g7, 22, 35) == hp(213, 346) &&
  min(as.integer(rownames(g_spr))) == 14L && cell(g_spr, 14, 42) == h$products[["5204"]]$cells$price[
    h$products[["5204"]]$cells$d_mm == 146 & h$products[["5204"]]$cells$l_cm == 420]
rec("Check 07: Forbidden cells empty, all other cells the file's price; whole-cm rows",
    ok(ok7), sprintf("Furu sagtømmer rows %s-%s cm (no 13, 14), %d empty cells, %d cells wrong | 21 cm @35 dm = %g (195 mm), 22 cm = %g (213 mm) | SPR first row %s cm = %g (146 mm)",
                     min(rownames(g7)), max(as.integer(rownames(g7))), n_empty, bad7,
                     cell(g7, 21, 35), cell(g7, 22, 35), min(as.integer(rownames(g_spr))), cell(g_spr, 14, 42)))


# ==============================================================================
section("08. Price length")
p8 <- products_from_defs(r$defs, r$pm)
pv <- list(treid = "t", plot_id = NA, species_group = "pine", DBH = 300, height_m = 18, height_cm = 1800L,
           diameterPosition = seq(0L, 1800L, 10L), DiameterValue = 330 - seq(0, 1800, 10) * 0.15)
cand <- generate_candidate_logs_one_tree(pv, p8$pd, p8$lc, stump_height_cm = 10L)
c36 <- cand[cand$ProductKey == K_PINE_SAW & cand$LogLength == 360 & cand$eligible, ][1L, ]
v358 <- price_volume_m3("Top cylinder", c36$TopDiameter_ub, 358, adjustment = "None")
v360 <- price_volume_m3("Top cylinder", c36$TopDiameter_ub, 360, adjustment = "None")
c40 <- cand[cand$ProductKey == K_PINE_SAW & cand$LogLength == 400 & cand$eligible, ][1L, ]
pb <- products_from_defs(base_defs, pm_minimal(load_price_matrix_long(root_dir)))
ok8 <- isTRUE(all.equal(c36$price_volume_m3, v358, tolerance = 1e-3)) && !isTRUE(all.equal(v358, v360)) &&
  isTRUE(all.equal(c40$price_volume_m3, price_volume_m3("Top cylinder", c40$TopDiameter_ub, 400, adjustment = "None"), tolerance = 1e-3)) &&
  identical(p8$lc$PriceLength_cm[p8$lc$ProductKey == K_SPR], p8$lc$LogLength[p8$lc$ProductKey == K_SPR]) &&
  identical(names(pb$lc), c("ProductKey", "LogLength", "LogLength_dm"))
rec("Check 08: Price volume on the class lower limit for Furu sagtømmer only; base products unchanged",
    ok(ok8), sprintf("36 dm log, top %.1f mm: price volume %.5f (358 cm: %.5f, 360 cm: %.5f) | 40 dm on 400 cm: %s | SPR on cut length: %s | base LengthClasses columns: %s",
                     c36$TopDiameter_ub, c36$price_volume_m3, v358, v360,
                     isTRUE(all.equal(c40$price_volume_m3, price_volume_m3("Top cylinder", c40$TopDiameter_ub, 400, adjustment = "None"), tolerance = 1e-3)),
                     identical(p8$lc$PriceLength_cm[p8$lc$ProductKey == K_SPR], p8$lc$LogLength[p8$lc$ProductKey == K_SPR]),
                     paste(names(pb$lc), collapse = ",")))


# ==============================================================================
section("09. Errors")
not_xml <- tempfile(fileext = ".hpr"); writeLines("not xml at all", not_xml)
err <- function(f) { x <- read_hpr(f); if (isTRUE(x$ok)) "(no error)" else paste(x$errors, collapse = " / ") }
e9 <- c(
  not_xml   = err(not_xml),
  root      = err(variant(function(l) gsub("HarvestedProduction", "ProductionReport", l, fixed = TRUE))),
  message   = err(variant(function(l) sub1(l, 'messageType="hpr"', 'messageType="pri"'))),
  unit      = err(variant(function(l) sub1(l, 'diameterUnit="mm"', 'diameterUnit="cm"'))),
  machine   = err(variant(function(l) gsub("Machine", "Machinery", l, fixed = TRUE))),
  dup_key   = err(variant(function(l) sub1(l, "<ProductKey>5102</ProductKey>", "<ProductKey>5101</ProductKey>"))),
  no_groups = err(variant(function(l) gsub("SpeciesGroupDefinition", "SpeciesGroupDef", l, fixed = TRUE))),
  no_prods  = err(variant(function(l) gsub("ClassifiedProductDefinition", "OtherDefinition", l, fixed = TRUE))))
none_map <- setNames(rep("none", 4L), h$species$key)
e9["no_species"] <- paste(hpr_to_scenario(h, none_map, base_defs = base_defs)$errors, collapse = " / ")
pat9 <- c(not_xml = "not a readable XML", root = "not a StanForD 2010", message = "'pri' message",
          unit = "Diameter unit is 'cm'", machine = "no Machine", dup_key = "defined twice: 5101",
          no_groups = "no species groups", no_prods = "no products", no_species = "Spruce or Pine")
hit9 <- mapply(function(t, p) grepl(p, t, fixed = TRUE), e9[names(pat9)], pat9)
rec("Check 09: File errors are reported and block the import",
    ok(all(hit9)), paste(sprintf("%s: %s", names(e9), ifelse(hit9[names(e9)], "ok", e9)), collapse = " | "))


# ==============================================================================
section("10. Warnings")
map_both_spruce <- sp_map; map_both_spruce["21"] <- "spruce"   # Furu and Gran as spruce
# Forbid every 135 mm price cell of product 5201.
forbid_class_5201_135 <- function(l) {
  r <- prod_lines(l, "5201")
  # The product's manual-only cells are empty cells since Phase 5b: priced here,
  # so that only the forbidden class is empty.
  l[r] <- sub(sprintf("<BuckingCriteria>%s</BuckingCriteria>", HPR_MANUAL),
              "<BuckingCriteria>No limit</BuckingCriteria>", l[r], fixed = TRUE)
  for (i in r[grepl('diameterClassLowerLimit="135"', l[r], fixed = TRUE)]) {
    j <- i + grep("<BuckingCriteria>", l[i:length(l)], fixed = TRUE)[1L] - 1L
    l[j] <- sub("<BuckingCriteria>[^<]*</BuckingCriteria>",
                sprintf("<BuckingCriteria>%s</BuckingCriteria>", HPR_FORBIDDEN), l[j])
  }
  l
}
warn_of <- function(f, map = sp_map) {
  x <- read_hpr(f); s <- hpr_to_scenario(x, map, base_defs = base_defs)
  c(x$warnings, s$warnings)
}
w10 <- list(
  unknown_group = warn_of(variant(function(l) in_prod(l, "5102", "<SpeciesGroupKey>21</SpeciesGroupKey>",
                                                      "<SpeciesGroupKey>999</SpeciesGroupKey>"))),
  dia_over_bark = warn_of(variant(function(l) in_prod(l, "5201", "<DiameterUnderBark>true", "<DiameterUnderBark>false"))),
  vol_over_bark = warn_of(variant(function(l) in_prod(l, "5201", "<VolumeUnderBark>true", "<VolumeUnderBark>false"))),
  method        = warn_of(variant(function(l) in_prod(l, "5204", ">Calculated Norwegian mid<", ">Unsupported method<"))),
  top_position  = warn_of(variant(function(l) in_prod(l, "5204", 'volumeDiameterTopPosition="10"',
                                                      'volumeDiameterTopPosition="20"'))),
  margin        = warn_of(variant(function(l) in_prod(l, "5201", "<LengthClassMargin>0", "<LengthClassMargin>5"))))
pat10 <- c(unknown_group = "missing or unknown species group", dia_over_bark = "Diameters over bark",
           vol_over_bark = "Price volume over bark", method = "'Unsupported method' is not available",
           top_position = "Volume top position 20 cm", margin = "margins ignored")
hit10 <- mapply(function(w, p) any(grepl(p, w, fixed = TRUE)), w10[names(pat10)], pat10)
# Two groups as one species with a duplicate name: it is renamed, and that is
# noted in info (not shown); so is the merged species.
dup <- hpr_to_scenario(read_hpr(variant(function(l) in_prod(l, "5102", "Furu massevirke", "Gran massevirke"))),
                       map_both_spruce, base_defs = base_defs)
renamed <- isTRUE(dup$ok) && any(grepl("Renamed a second 'Gran massevirke'", dup$info, fixed = TRUE)) &&
  any(grepl("are all spruce", dup$info, fixed = TRUE)) && length(dup$warnings) == 0L
rec("Check 10: Partial problems are warnings and the rest imports",
    ok(all(hit10) && renamed),
    paste(c(sprintf("%s: %s", names(pat10), ifelse(hit10, "ok", "MISSING")),
            sprintf("duplicate renamed and merged species noted in info, no warning: %s", renamed)), collapse = " | "))


# ==============================================================================
section("11. Run with the imported scenario")
tl <- perf_tree_list(100L)
f11 <- tempfile(fileext = ".csv"); pm_export(r$pm, f11)
res <- tryCatch(run_tree_list_bucking(tl, f11, root_dir, products = p8$pd, length_classes = p8$lc),
                error = function(e) conditionMessage(e))
ran <- is.list(res)
if (ran) {
  lg <- res$selected_logs_all
  pd <- p8$pd[match(lg$ProductKey, p8$pd$ProductKey), ]
  lim_ok <- all(lg$TopDiameter_ub >= pd$MinTopDiameter - 1e-9 & lg$TopDiameter_ub <= pd$MaxTopDiameter + 1e-9)
  len_ok <- all(paste(lg$ProductKey, lg$LogLength) %in% paste(p8$lc$ProductKey, p8$lc$LogLength))
  mat <- lg[p8$pd$PriceType[match(lg$ProductKey, p8$pd$ProductKey)] == "matrix", ]
  priced <- paste(r$pm$ProductKey, r$pm$LengthClass_dm, r$pm$PriceDiameterClass_cm)
  forb_ok <- all(paste(mat$ProductKey, mat$LengthClass_dm, mat$PriceDiameterClass_cm_used) %in% priced)
  ps11 <- lg[lg$ProductKey == K_PINE_SAW, ]
  pv_ok <- nrow(ps11) > 0L && isTRUE(all.equal(tolerance = 1e-3, ps11$price_volume_m3,
    price_volume_m3("Top cylinder", ps11$TopDiameter_ub, price_lengths(row(K_PINE_SAW)$PriceLengths_cm, ps11$LogLength),
                    adjustment = "None")))
  # Gran energi (grade 6 only) does not permit the reference grade: a stem without grade data
  # (a tree list) never gets it (2026-10-28).
  used <- setdiff(keys[r$defs$Name != "Waste"], c(unique(lg$ProductKey), "spruce_gran_energi"))
  tabs <- res[vapply(res, is.data.frame, logical(1))]
  coord_cols <- unique(unlist(lapply(tabs, function(t) grep("lat|lon|coord|altitude", names(t), value = TRUE,
                                                             ignore.case = TRUE))))
}
ok11 <- ran && lim_ok && len_ok && forb_ok && pv_ok && length(used) == 0L && length(coord_cols) == 0L
rec("Check 11: A tree-list run with the imported scenario respects limits, lengths and forbidden cells",
    ok(ok11), if (!ran) paste("run failed:", res) else
      sprintf("%d logs | products not used: %s | top limits %s | lengths %s | no forbidden cell %s | Furu sagtømmer price volume on class limits %s (%d logs) | coordinate-like columns: %s",
              nrow(lg), if (length(used)) paste(used, collapse = ",") else "none", lim_ok, len_ok,
              forb_ok, pv_ok, nrow(ps11), if (length(coord_cols)) paste(coord_cols, collapse = ",") else "none"))


# ==============================================================================
section("12. Scenario file and comparison")
f12 <- tempfile(fileext = ".xlsx"); scenario_export(r$defs, r$pm, f12)
back <- scenario_import(f12)
d_nopl <- r$defs; d_nopl$PriceLengths_cm <- NA_character_
pb12 <- products_from_defs(d_nopl, r$pm)
cmp <- tryCatch(run_tree_list_bucking(tl, f11, root_dir, products = p8$pd, length_classes = p8$lc,
                                      scenario = list(price_matrix_path = f11, products = pb12$pd,
                                                      length_classes = pb12$lc)),
                error = function(e) conditionMessage(e))
cmp_ok <- FALSE
if (is.list(cmp)) {
  a12 <- cmp$selected_logs_all; b12 <- cmp$scenario$selected_logs_all
  a12 <- a12[a12$ProductKey == K_PINE_SAW & a12$LogLength == 360, ]
  b12 <- b12[b12$ProductKey == K_PINE_SAW & b12$LogLength == 360, ]
  top_a <- price_volume_m3("Top cylinder", a12$TopDiameter_ub, 358, adjustment = "None")
  top_b <- price_volume_m3("Top cylinder", b12$TopDiameter_ub, 360, adjustment = "None")
  cmp_ok <- nrow(a12) > 0L && nrow(b12) > 0L && isTRUE(all.equal(a12$price_volume_m3, top_a, tolerance = 1e-3)) &&
    isTRUE(all.equal(b12$price_volume_m3, top_b, tolerance = 1e-3))
}
ok12 <- isTRUE(back$ok) && identical(back$defs$PriceLengths_cm, r$defs$PriceLengths_cm) &&
  isTRUE(scenarios_differ(r$defs, r$pm, d_nopl, r$pm)) && !isTRUE(scenarios_differ(r$defs, r$pm, back$defs, back$pm)) &&
  cmp_ok
rec("Check 12: Price lengths survive the scenario file; a scenario without them differs and is priced on the cut",
    ok(ok12), sprintf("round trip %s, price lengths kept %s | differs without them %s, equal after round trip %s | comparison: A on 358 cm, B on 360 cm %s",
                      isTRUE(back$ok), identical(back$defs$PriceLengths_cm, r$defs$PriceLengths_cm),
                      isTRUE(scenarios_differ(r$defs, r$pm, d_nopl, r$pm)),
                      !isTRUE(scenarios_differ(r$defs, r$pm, back$defs, back$pm)),
                      if (is.list(cmp)) cmp_ok else paste("failed:", cmp)))


# ==============================================================================
section("13. Fully forbidden inner diameter class")
# Every 135 mm cell of 5201 (Gran massevirke) forbidden, between priced 90 and
# 180 mm classes: rows 14-17 cm stay as empty rows and are never chosen.
r13 <- hpr_to_scenario(read_hpr(variant(forbid_class_5201_135)), sp_map, base_defs = base_defs)
K13 <- "spruce_gran_massevirke"
ok13 <- FALSE; det13 <- "import failed"
if (isTRUE(r13$ok)) {
  g13 <- pm_to_grid(r13$pm, K13)
  rows13 <- as.integer(rownames(g13))
  empty_ok <- identical(rows13, 4:18) && all(is.na(as.matrix(g13[as.character(14:17), ]))) &&
    all(!is.na(as.matrix(g13[as.character(c(4:13, 18)), ])))
  warn13 <- any(grepl("14, 15, 16, 17 cm fully forbidden: empty rows", r13$info, fixed = TRUE)) &&
    !any(grepl("fully forbidden", r13$warnings, fixed = TRUE))   # info, not shown
  valid13 <- isTRUE(check_price_set(r13$defs, r13$pm)$ok)
  # Scenario file (wide sheets) and long CSV round trips keep the empty rows.
  fx13 <- tempfile(fileext = ".xlsx"); scenario_export(r13$defs, r13$pm, fx13)
  b13 <- scenario_import(fx13)
  xlsx_ok <- isTRUE(b13$ok) && same_prices(b13$pm, r13$pm, K13)
  fl13 <- tempfile(fileext = ".csv"); pm_export(r13$pm, fl13)
  up13 <- read_price_matrix_upload(fl13, fl13, r13$pm, matrix_keys = assortment_table_keys(r13$defs))
  long_ok <- length(up13$errors) == 0L && isTRUE(check_price_set(r13$defs, up13$long)$ok) &&
    same_prices(pm_minimal(up13$long), r13$pm, K13)
  # Editing another cell (as the grid does) keeps them.
  g_ed <- g13; g_ed["18", "31"] <- 999
  pm_ed <- pm_from_grid(g_ed, K13, r13$pm)
  edit_ok <- isTRUE(check_price_set(r13$defs, pm_ed)$ok) &&
    all(is.na(as.matrix(pm_to_grid(pm_ed, K13)[as.character(14:17), ])))
  # A run never chooses the empty classes; without the forbidden class it
  # does. Spruce sawlogs (Kubb, SPR) are left out of both runs, so pulpwood
  # is the spruce product at 14-17 cm.
  no_saw <- function(s) {
    k <- assortment_table_keys(s$defs)
    drop <- k %in% c("spruce_gran_kubb", K_SPR)
    list(defs = s$defs[!drop, , drop = FALSE], pm = s$pm[!s$pm$ProductKey %in% k[drop], , drop = FALSE])
  }
  run_of <- function(s) {
    p <- products_from_defs(s$defs, s$pm); f <- tempfile(fileext = ".csv"); pm_export(s$pm, f)
    out <- tryCatch(run_tree_list_bucking(tl, f, root_dir, products = p$pd, length_classes = p$lc),
                    error = function(e) conditionMessage(e))
    unlink(f); out
  }
  run13 <- run_of(no_saw(r13)); ref13 <- run_of(no_saw(r))
  if (is.list(run13) && is.list(ref13)) {
    l13 <- run13$selected_logs_all; l13 <- l13[l13$ProductKey == K13, ]
    in_empty <- sum(l13$PriceDiameterClass_cm_used %in% 14:17)
    l_ref <- ref13$selected_logs_all; l_ref <- l_ref[l_ref$ProductKey == K13, ]
    ref_empty <- sum(l_ref$PriceDiameterClass_cm_used %in% 14:17)
    run_ok <- nrow(l13) > 0L && in_empty == 0L && ref_empty > 0L
  } else { run_ok <- FALSE; in_empty <- NA; ref_empty <- NA }
  unlink(c(fx13, fl13))
  ok13 <- empty_ok && warn13 && valid13 && xlsx_ok && long_ok && edit_ok && run_ok
  det13 <- sprintf("imported, rows %d-%d, 14-17 cm empty and the rest priced %s | warning %s | valid %s | scenario xlsx round trip %s | long CSV round trip %s | grid edit keeps them %s | run: %s logs in 14-17 cm (%s without the forbidden class), %d Gran massevirke logs",
                   min(rows13), max(rows13), empty_ok, warn13, valid13, xlsx_ok, long_ok, edit_ok,
                   in_empty, ref_empty, if (is.list(run13)) nrow(l13) else 0L)
}
rec("Check 13: A fully forbidden inner diameter class stays as empty rows, valid and never chosen",
    ok(ok13), det13)


# ==============================================================================
section("14. Large files: the part before the first stem, .gz and .zip")
same_defs <- function(a, b) isTRUE(a$ok) && identical(a$species, h$species) && identical(a$products, h$products)
# A stem before the products: the definitions are not all before it, so the
# whole file is read.
stem_first <- function(l) {
  s <- grep("<Stem>", l, fixed = TRUE)[1L]; e <- grep("</Stem>", l, fixed = TRUE)[1L]
  p <- grep("<ProductDefinition>", l, fixed = TRUE)[1L]
  append(l[-(s:e)], l[s:e], after = p - 1L)
}
h_whole <- read_hpr(variant(stem_first))
# "<Stem>" inside a species group's biomass function is not a stem record.
biomass <- function(l) {
  i <- grep("<SpeciesGroupName>", l, fixed = TRUE)[1L]
  append(l, "<BioMassFunctions><Detailed><Stem>370</Stem></Detailed></BioMassFunctions>", after = i)
}
h_bio <- read_hpr(variant(biomass))
gz <- tempfile(fileext = ".hpr.gz"); con <- gzfile(gz, "wb"); writeLines(fx, con, useBytes = TRUE); close(con)
h_gz <- read_hpr(gz, "fixture.hpr.gz")
zd <- tempfile("zipsrc"); dir.create(zd); file.copy(FIXTURE, file.path(zd, "fixture.hpr"))
zf <- tempfile(fileext = ".zip"); zip::zipr(zf, file.path(zd, "fixture.hpr"))
h_zip <- read_hpr(zf, "fixture.zip")
writeLines("no hpr here", file.path(zd, "readme.txt"))
zn <- tempfile(fileext = ".zip"); zip::zipr(zn, file.path(zd, "readme.txt"))
h_nozip <- read_hpr(zn, "other.zip")
ok14 <- identical(h$header$read, "prefix") && h$header$mb_read < h$header$mb_file &&
  identical(h_whole$header$read, "whole") && same_defs(h_whole) &&
  identical(h_bio$header$read, "prefix") && isTRUE(h_bio$ok) && identical(h_bio$products, h$products) &&
  identical(h_gz$header$read, "prefix") && same_defs(h_gz) &&
  same_defs(h_zip) && !isTRUE(h_nozip$ok) && any(grepl("contains no .hpr file", h_nozip$errors, fixed = TRUE))
rec("Check 14: Only the part before the first stem is read (whole file if needed); .gz and .zip",
    ok(ok14), sprintf("fixture: %s, %s of %s MB | stem before the products: %s, same definitions %s | <Stem> in a biomass function: %s, same products %s | .gz: %s, same %s | .zip: same %s | zip without .hpr: '%s'",
                      h$header$read, h$header$mb_read, h$header$mb_file, h_whole$header$read, same_defs(h_whole),
                      h_bio$header$read, identical(h_bio$products, h$products), h_gz$header$read, same_defs(h_gz),
                      same_defs(h_zip), paste(h_nozip$errors, collapse = " ")))
unlink(c(gz, zf, zn, zd), recursive = TRUE)


# ==============================================================================
section("15. Import message: warnings only for what is lost or replaced")
# The fixture import loses nothing: no warnings; rounding, whole-cm classes,
# and forbidden cells are info (the file's mm volume diameter is used since 2026-11-11) (documented rules).
info_pat <- c("rounded up to whole dm", "not in whole cm", "forbidden cell")
in_info <- vapply(info_pat, function(p) any(grepl(p, r$info, fixed = TRUE)), logical(1))
in_warn <- vapply(info_pat, function(p) any(grepl(p, r$warnings, fixed = TRUE)), logical(1))
# Something lost: a product without priced cells (ticked anyway), a length
# class without a whole-dm length; replaced: an unsupported volume method.
no_cells <- variant(function(l) in_prod(l, "5203", "<BuckingCriteria>No limit</BuckingCriteria>",
                                        sprintf("<BuckingCriteria>%s</BuckingCriteria>", HPR_FORBIDDEN), all = TRUE))
h15 <- read_hpr(no_cells)
r15 <- hpr_to_scenario(h15, sp_map, keep = c("5101", "5203", "5204"), base_defs = base_defs)
w_skip <- any(grepl("Gran kubb not imported: no priced cells", r15$warnings, fixed = TRUE))
w_drop <- any(grepl("321 cm dropped", r6$warnings, fixed = TRUE))
w_meth <- any(grepl("the frustum (Top", w10$method, fixed = TRUE))
ok15 <- length(r$warnings) == 0L && all(in_info) && !any(in_warn) && w_skip && w_drop && w_meth
rec("Check 15: The import shows warnings only when something is lost or replaced",
    ok(ok15), sprintf("fixture import: %d warnings, info has %s | skipped product warned %s | dropped length class warned %s | replaced volume method warned %s",
                      length(r$warnings), paste(sprintf("%s=%s", info_pat, in_info), collapse = ", "),
                      w_skip, w_drop, w_meth))


# ==============================================================================
section("16. Imported Mid product")
# Furu sagtømmer (pine, length as defined in LengthClasses, diameter in
# mm) with VolumeDiameterCategory Mid, like the Mid sawlogs of a real file.
f16 <- variant(function(l) in_prod(l, "5101", ">Top</VolumeDiameterCategory>", ">Mid</VolumeDiameterCategory>"))
h16 <- read_hpr(f16)
r16 <- hpr_to_scenario(h16, sp_map, base_defs = base_defs)
d16 <- r16$defs[assortment_table_keys(r16$defs) == K_PINE_SAW, , drop = FALSE]
imp16 <- isTRUE(r16$ok) && identical(h16$products[["5101"]]$volume_method, "Mid") &&
  length(c(h16$warnings, r16$warnings)) == 0L && nrow(d16) == 1L &&
  identical(d16$VolumeDiameterCategory, "Mid") &&
  identical(d16$PriceLengths_cm, row(K_PINE_SAW)$PriceLengths_cm) &&
  identical(d16$VolumeDiameterAdjustment, "None")      # the file says "Measured diameter in mm": the mid diameter is not rounded
# Candidates on check 8's pine stem: a 36 dm log is priced on the under-bark
# diameter at the middle of the cut log, over the class lower limit (358 cm);
# the price class still comes from the top diameter.
p16 <- products_from_defs(r16$defs, r16$pm)
c16 <- generate_candidate_logs_one_tree(pv, p16$pd, p16$lc, stump_height_cm = 10L)
c16 <- c16[c16$ProductKey == K_PINE_SAW & c16$LogLength == 360 & c16$eligible, ][1L, ]
pvu <- add_under_bark_profile(pv)
mid16 <- approx(pvu$diameterPosition, pvu$DiameterValueUB, (c16$StartPos + c16$StopPos) / 2)$y
v16 <- price_volume_m3("Mid", NA, 358, adjustment = "None", mid_d_mm = mid16)
v16cut <- price_volume_m3("Mid", NA, 360, adjustment = "None", mid_d_mm = mid16)
cand16 <- isTRUE(all.equal(c16$price_volume_m3, v16)) && !isTRUE(all.equal(v16, v16cut)) &&
  !isTRUE(all.equal(v16, c36$price_volume_m3)) &&
  identical(c16$PriceDiameterClass_cm, as.integer(floor(c16$TopDiameter / 10)))
# A run with the imported scenario chooses the Mid product.
f16pm <- tempfile(fileext = ".csv"); pm_export(r16$pm, f16pm)
res16 <- tryCatch(run_tree_list_bucking(tl, f16pm, root_dir, products = p16$pd, length_classes = p16$lc),
                  error = function(e) conditionMessage(e))
run16 <- is.list(res16) && any(res16$selected_logs_all$ProductKey == K_PINE_SAW) &&
  all(!is.na(res16$selected_logs_all$price_volume_m3[res16$selected_logs_all$ProductKey == K_PINE_SAW]))
rec("Check 16: An imported Mid product maps to Mid without a warning, is priced on the mid diameter over the class lower limit, and is chosen in a run",
    ok(imp16 && cand16 && run16),
    sprintf("import: Mid %s, %d warnings, price lengths kept %s | 36 dm log from %d cm: mid %.1f mm, top %.1f mm (class %s), price volume %.5f (358 cm: %.5f, cut 360 cm: %.5f, Top: %.5f) | run: %s",
            identical(d16$VolumeDiameterCategory, "Mid"), length(c(h16$warnings, r16$warnings)),
            identical(d16$PriceLengths_cm, row(K_PINE_SAW)$PriceLengths_cm), c16$StartPos, mid16,
            c16$TopDiameter, c16$PriceDiameterClass_cm, c16$price_volume_m3, v16, v16cut, c36$price_volume_m3,
            if (is.list(res16)) sprintf("%d Mid logs", sum(res16$selected_logs_all$ProductKey == K_PINE_SAW))
            else paste("failed:", res16)))
unlink(c(f11, f12, f16, f16pm))

section("17. The file's own volume method per product (0.3.1)")
# The file's Top is the cylinder at the top diameter (Top cylinder); the frustum is kept only as the
# fallback for a method that is not known, with one warning per method (not per product).
r17 <- hpr_to_scenario(h, sp_map, base_defs = base_defs)
m17 <- setNames(r17$defs$VolumeDiameterCategory, assortment_table_keys(r17$defs))
f17 <- variant(function(l) in_prod(in_prod(l, "5204", ">Calculated Norwegian mid<", ">Unsupported method<"),
                                   "5203", ">All diameters (solid volume)<", ">Unsupported method<"))
x17 <- read_hpr(f17); s17 <- hpr_to_scenario(x17, sp_map, base_defs = base_defs)
m17b <- setNames(s17$defs$VolumeDiameterCategory, assortment_table_keys(s17$defs))
w17 <- grep("Unsupported method", s17$warnings, value = TRUE)
rec("Check 17: Top maps to Top cylinder, the other file methods keep their names; an unknown method gets the frustum (Top) with one warning per method",
    ok(m17[[K_PINE_SAW]] == "Top cylinder" && m17[["spruce_gran_sagtommer"]] == "Calculated Norwegian mid" &&
         m17[["spruce_gran_kubb"]] == "All diameters (solid volume)" &&
         m17b[["spruce_gran_sagtommer"]] == "Top" && m17b[["spruce_gran_kubb"]] == "Top" && length(w17) == 1L &&
         !any(grepl("^Gran kubb: Volume method", s17$warnings))),
    sprintf("pine sawlog %s | spruce sawlog %s -> %s | spruce kubb %s -> %s | warnings about the unknown method: %d",
            m17[[K_PINE_SAW]], m17[["spruce_gran_sagtommer"]], m17b[["spruce_gran_sagtommer"]],
            m17[["spruce_gran_kubb"]], m17b[["spruce_gran_kubb"]], length(w17)))


# ==============================================================================
write_audit_outputs(E$results, audit_csv, audit_txt)
cat("Audit 25 complete.\n")
