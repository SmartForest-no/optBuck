# The harvester's recorded logs are candidates of the best possible bucking in the bucking check.

example_file <- function() system.file("extdata", "example.hpr", package = "optBuck")

test_that("the recorded bucking is feasible and no stem's yield index exceeds 1", {
  skip_if_not_installed("taperNOR")
  for (f in c(fixture("hpr_check_synthetic.hpr"), example_file())) {
    p <- bucking_check(f, stage = "prepare")
    x <- bucking_check(stage = "finish", prep = p, b = buck_job(p$job))
    expect_true(x$ok)
    s <- x$stems[x$stems$use, ]
    expect_true(all(s$value_rec <= s$value_opt + 1e-6))
    expect_true(all(s$yield[s$value_opt > 0] <= 1 + 1e-9))
    expect_length(x$flagged$rec_gt_opt, 0L)
    # feasible: the recorded candidates of a stem do not overlap and add up to its recorded value
    for (k in s$StemKey) {
      rx <- p$job$pvs[[k]]$recorded_candidates
      expect_equal(sum(rx$value_nok), s$value_rec[s$StemKey == k], tolerance = 1e-9)
      n <- length(rx$dp_start)
      if (n > 1L) expect_true(all(rx$dp_start[-1L] >= rx$dp_stop[-n]))
    }
  }
})

test_that("recorded candidates only ever raise the best value, and leave the recorded one alone", {
  skip_if_not_installed("taperNOR")
  new <- bucking_check(example_file())
  op <- options(optbuck.check_recorded_candidates = FALSE); on.exit(options(op))
  grid <- bucking_check(example_file())
  expect_identical(new$stems$StemKey, grid$stems$StemKey)
  expect_equal(new$stems$value_rec, grid$stems$value_rec)
  expect_true(all(new$stems$value_opt >= grid$stems$value_opt - 1e-5))
  # without them the optimum is below the harvester on some stems (the reason for adding them)
  expect_equal(sum(grid$stems$use & grid$stems$yield > 1 + 1e-9, na.rm = TRUE), 17L)
  # the best bucking uses some of the recorded cuts off the 10 cm grid
  expect_true(any(new$logs$optimal$StartPos %% 10 != 0))
  expect_false(any(grid$logs$optimal$StartPos %% 10 != 0))
})

test_that("a log recorded 1 cm into the previous one can still follow it", {
  pv <- list(species_group = "spruce", diameterPosition = seq(0L, 1000L, 10L),
             DiameterValue = seq(320, 120, length.out = 101L), DiameterValueUB = seq(300, 100, length.out = 101L))
  rec <- data.frame(stem_key = "1", waste = FALSE, akey = "spruce_saw", StartPos = c(0, 373), StopPos = c(374, 747),
                    LogLength = c(374, 374), value_nok = c(100, 80), price_volume_m3 = c(0.2, 0.15),
                    PriceNOKperM3 = c(500, 533), PriceDiameterClass_cm = c(22L, 15L), class_dm = c(37, 37),
                    commercial_volume_m3 = c(0.22, 0.16), TopUb_calc = c(225, 151), class_cm = c(370, 370),
                    len_out = c(FALSE, FALSE), stringsAsFactors = FALSE)
  plan <- list(spruce = list(products = list(list(pk = "spruce_saw", top_offset = 0, priority = 1, ub = TRUE, min_top = 0,
                                                  max_top = Inf, min_butt = 0, max_butt = Inf, butt = NA_character_, ref_ok = TRUE))))
  prodmap <- data.frame(HprProductKey = "1", Species = "spruce", key = "spruce_saw", stringsAsFactors = FALSE)
  rx <- add_recorded_candidates(list("1" = pv), rec, plan, prodmap, c(spruce_saw = "sawlog"), c(spruce_saw = 40))[["1"]]$recorded_candidates
  expect_identical(rx$deviates_from, c("", ""))
  expect_identical(rx$dp_start, c(0L, 374L))
  expect_identical(rx$StartPos, c(0L, 373L))          # reported as recorded
  res <- .dp_select(rx$dp_start, rx$dp_stop, rx$value_nok, rx$ProductPriority, c(1L, 1L))
  expect_equal(res$best, 180)
})

test_that("simulations give the same results as before", {
  skip_if_not_installed("taperNOR")
  r <- buck_hpr(example_file())
  expect_equal(nrow(r$selected_logs_all), 1749L)
  expect_equal(sum(r$tree_summary$total_value_nok), 84802.2134389, tolerance = 1e-10)
  s <- buck_stem(c(20, 30, 40), c(18, 22, 27), c("spruce", "pine", "spruce"))
  expect_equal(nrow(s$selected_logs_all), 14L)
  expect_equal(sum(s$tree_summary$total_value_nok), 921.092364082, tolerance = 1e-10)
})

test_that("each recorded log says which instructions it breaks", {
  pv <- list(species_group = "spruce", diameterPosition = seq(0L, 1000L, 10L), DiameterValue = seq(320, 120, length.out = 101L),
             DiameterValueUB = seq(300, 100, length.out = 101L), grade = rep(c(1, 4), c(50L, 51L)),
             reject = seq(0L, 1000L, 10L) >= 800L)
  q <- list(pk = "saw", top_offset = 0, priority = 1, ub = TRUE, min_top = 150, max_top = Inf, min_butt = 0, max_butt = Inf,
            butt = NA_character_, ref_ok = TRUE, grades = 1)
  products <- list(q, utils::modifyList(q, list(pk = "butt", butt = "only", min_top = 0, grades = c(1, 4))))
  opt_plan <- list(products = products, use_grades = TRUE, reject_zones = TRUE)
  r <- data.frame(key = c("saw", "saw", "butt", "saw"), waste = FALSE, StartPos = c(0, 504, 504, 806), StopPos = c(496, 874, 700, 960),
                  len_out = c(FALSE, FALSE, FALSE, TRUE), class_cm = c(490, 370, 190, 150), PriceDiameterClass_cm = c(20L, 12L, 15L, 10L))
  dev <- function(...) .recorded_deviations(pv, r, products, c(1L, 1L, 2L, 1L), ..., cap = c(saw = 40, butt = 40))
  expect_identical(dev(opt_plan, manual_cells = character(0)),
                   c("", "diameter limit; grade; waste zone", "butt log rule", "length limit; diameter limit; grade; waste zone"))
  # a product the best bucking may not use, and a manual-only cell when the check does not allow those
  opt_plan$products <- products[1L]
  expect_identical(dev(opt_plan, manual_cells = "saw 490 20")[c(1L, 3L)], c("manual-only cell", "product; butt log rule"))
})

test_that("the best bucking's logs and stems record which are the harvester's own and which deviate", {
  skip_if_not_installed("taperNOR")
  x <- bucking_check(example_file())
  o <- x$logs$optimal
  expect_type(o$recorded_candidate, "logical")
  expect_false(anyNA(o$deviates_from))
  expect_true(all(o$deviates_from[!o$recorded_candidate] == ""))
  expect_true(all(unlist(strsplit(o$deviates_from, "; ", fixed = TRUE)) %in% CHECK_DEVIATIONS))
  # a recorded candidate is one of the stem's recorded logs, with the same positions and value
  own <- o[o$recorded_candidate, ]; rec <- x$logs$recorded
  m <- match(paste(own$treid, own$StartPos, own$StopPos), paste(rec$stem_key, rec$StartPos, rec$StopPos))
  expect_false(anyNA(m))
  expect_equal(own$value_nok, rec$value_nok[m])
  # the best bucking's own logs are on the 10 cm grid and within the length classes
  expect_true(all(o$StartPos[!o$recorded_candidate] %% 10 == 0))
  count <- function(i) as.integer(table(factor(o$treid[i], levels = x$stems$StemKey)))
  expect_identical(x$stems$n_opt_recorded, count(o$recorded_candidate))
  expect_identical(x$stems$n_opt_deviating, count(o$deviates_from != ""))
  u <- x$stems$StemKey[x$stems$use]
  expect_equal(x$deviations$n_logs, sum(o$treid %in% u & o$deviates_from != ""))
  expect_equal(x$deviations$n_stems, sum(x$stems$use & x$stems$n_opt_deviating > 0))
  # example.hpr: some of the best bucking's logs are the harvester's, all of them within the instructions
  expect_gt(sum(o$recorded_candidate), 0)
  expect_equal(x$deviations$n_logs, 0)
})

test_that("only the bucking check can add recorded candidates, which are exempt from the instructions", {
  ns <- asNamespace("optBuck")
  funs <- Filter(function(n) is.function(get(n, ns)), ls(ns, all.names = TRUE))
  src <- vapply(funs, function(n) paste(deparse(get(n, ns)), collapse = "\n"), "")
  naming <- function(pattern) sort(names(src)[grepl(pattern, src, perl = TRUE)])
  calling <- function(f) sort(funs[vapply(funs, function(n) f %in% all.names(body(get(n, ns))), NA)])
  # the only way in: bucking_check() -> .bucking_check_run() -> add_recorded_candidates()
  expect_identical(calling("add_recorded_candidates"), ".bucking_check_run")
  expect_identical(calling(".bucking_check_run"), "bucking_check")
  expect_identical(calling("bucking_check"), character(0))
  # the profile field is written by add_recorded_candidates(), removed again, and read by the core
  expect_identical(naming("\\brecorded_candidates\\b"),
                   sort(c(".drop_recorded_candidates", ".price_and_buck_tree", "add_recorded_candidates")))
  # in the app only the background job of tab 5 runs the check
  app <- list.files(system.file("app", package = "optBuck"), "\\.R$", full.names = TRUE, recursive = TRUE)
  expect_gt(length(app), 5L)
  code <- lapply(setNames(app, basename(app)), function(f)          # the code without its comments
    unlist(lapply(parse(f, keep.source = FALSE, encoding = "UTF-8"), deparse)))
  with_text <- function(pattern) sort(names(code)[vapply(code, function(l) any(grepl(pattern, l)), NA)])
  expect_identical(with_text("add_recorded_candidates|recorded_candidates|bucking_check_run"), character(0))
  expect_identical(with_text("\"bucking_check\"|\\bbucking_check\\("), "helpers_jobs.R")
  expect_identical(with_text("\\brun_check_async\\("), "check.R")
})

test_that("no other function reaches the recorded candidates, nor does the check's result carry them", {
  skip_if_not_installed("taperNOR")
  x <- bucking_check(fixture("hpr_check_synthetic.hpr"))
  expect_false(any(vapply(x$job$pvs, function(pv) "recorded_candidates" %in% names(pv), NA)))
  op <- options(optbuck.workers = 1L); on.exit(options(op))
  testthat::local_mocked_bindings(add_recorded_candidates = function(...) stop("recorded candidates reached"))
  # the mock is in force ...
  expect_match(bucking_check(fixture("hpr_check_synthetic.hpr"))$errors, "recorded candidates reached")
  # ... and nothing else runs into it, or has the check's columns
  f <- example_file()
  trees <- data.frame(tree_id = c("1", "2"), species = "spruce", dbh = c("28", "34"), height = c("22", "25"))
  ins <- hpr_instructions(f)
  runs <- list(buck_stem(c(28, 34), c(22, 25), "spruce"), buck_tree_list(trees), buck_hpr(f))
  for (r in runs) expect_false(any(c("recorded_candidate", "deviates_from") %in% names(r$selected_logs_all)))
  expect_no_error(compare_instructions(f, ins, default_instructions(), cache = FALSE))
  expect_no_error(tune_prices(f, ins, max_iter = 1L, cache = FALSE))
})
