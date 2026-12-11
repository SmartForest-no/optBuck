test_that("the bucking check compares recorded and best possible bucking", {
  skip_if_not_installed("taperNOR")
  x <- bucking_check(fixture("hpr_check_synthetic.hpr"))
  expect_true(x$ok)
  kf <- x$key_figures
  expect_equal(kf$stems[1], 7)
  expect_equal(kf$yield[1], 0.994127035650, tolerance = 1e-9)
  # stems 1 and 6 are recorded as the best bucking
  s <- x$stems
  expect_equal(s$yield[s$StemKey %in% c("1", "6")], c(1, 1))
  # stem 9 is incomplete (one waste log on 8 m of profile), stem 7 is multi-tree
  expect_true(all(c("7", "9") %in% x$excluded$treid))
  expect_equal(x$n_incomplete, 1L)
  # a possible broken top is flagged, not excluded
  expect_true(s$possible_broken_top[s$StemKey == "5"] && s$use[s$StemKey == "5"])
})

test_that("only the products the harvester used are in the best possible bucking", {
  skip_if_not_installed("taperNOR")
  used <- bucking_check(fixture("hpr_check_synthetic.hpr"))
  all_p <- bucking_check(fixture("hpr_check_synthetic.hpr"), used_only = FALSE)
  expect_lt(used$key_figures$value_opt[1], all_p$key_figures$value_opt[1])
  expect_lt(used$n_products, all_p$n_products)
})

test_that("a product counts as used with at least 1 % of a species' recorded logs", {
  mk <- function(n, key, sp = "1") data.frame(waste = FALSE, ProductKey = rep(key, n), species_key = sp, stringsAsFactors = FALSE)
  lg <- rbind(mk(990, "A"), mk(10, "B"), mk(9, "C"), mk(1, "D"),     # spruce: 1000 + 10 + ... logs
              mk(50, "A", "2"), mk(3, "E", "2"),                       # pine: E is 3/53 = 5.7 %
              data.frame(waste = TRUE, ProductKey = "W", species_key = "1", stringsAsFactors = FALSE))
  smap <- c("1" = "spruce", "2" = "pine")
  # spruce has 1010 logs: B has 10 (0.99 %), C 9, D 1 -> only A is used; pine: A and E
  expect_setequal(check_used_products(lg, smap), c("A", "E"))
  lg2 <- rbind(lg, mk(2, "B"))                                          # B: 12 of 1012 = 1.19 %
  expect_true("B" %in% check_used_products(lg2, smap))
  expect_equal(CHECK_USED_MIN_SHARE, 0.01)
  expect_length(check_used_products(lg[0, ], smap), 0L)
})

test_that("recorded logs of a product below the used threshold are still valued", {
  f <- fixture("hpr_check_synthetic.hpr")
  a <- bucking_check(f, used_only = TRUE)
  expect_true(a$ok)
  rec <- a$logs$recorded
  expect_false(any(rec$unknown_product))                   # every recorded product has a price
  # a high threshold drops products from the optimiser only: the recorded value stays the same
  op <- options(optbuck.check_used_min_share = 0.7); on.exit(options(op))   # only the pine product stays
  b <- bucking_check(f, used_only = TRUE)
  # a dropped product is in the best bucking only as the harvester's own log (a recorded candidate)
  at <- function(d, stem) paste(stem, d$StartPos, d$StopPos)
  pine <- b$logs$optimal$species_group == "pine"
  own <- at(b$logs$optimal, b$logs$optimal$treid) %in% at(b$logs$recorded, b$logs$recorded$stem_key)
  expect_true(all(own[!pine & !grepl("waste", b$logs$optimal$ProductKey)]))
  # ... and is marked as such
  o <- b$logs$optimal[!pine & !grepl("waste", b$logs$optimal$ProductKey), ]
  expect_gt(nrow(o), 0L)
  expect_true(all(o$recorded_candidate))
  expect_true(all(grepl("^product", o$deviates_from)))
  expect_equal(b$deviations$by_rule$logs[b$deviations$by_rule$rule == "product"], nrow(o))
  expect_gt(b$deviations$n_stems, 0L)
  expect_lte(b$key_figures$value_opt[1], a$key_figures$value_opt[1] + 1e-9)
  expect_equal(sum(b$logs$recorded$value_nok), sum(rec$value_nok))
  expect_false(any(b$logs$recorded$unknown_product))
})

test_that("recorded logs of a product priced on length classes are valued on the class length", {
  skip_if_not_installed("taperNOR")
  # example.hpr prices sawlogs on "Length as defined in LengthClasses" with class limits equal to the cut
  # lengths: a recorded sawlog of 523 cm in class 520 is valued on 520 cm, as the harvester does
  x <- bucking_check(system.file("extdata", "example.hpr", package = "optBuck"))
  rec <- x$logs$recorded
  saw <- rec[!is.na(rec$akey) & grepl("sagtommer", rec$akey) & rec$LogLength > rec$class_cm, ]
  expect_gt(nrow(saw), 100)
  # the yield index of the example file (before the fix 0.940 / 0.956 / 0.910)
  kf <- x$key_figures
  yi <- setNames(kf$value_rec / kf$value_opt, kf$scope)
  expect_equal(unname(yi[c("All species", "spruce", "pine")]), c(0.9379, 0.9533, 0.9070), tolerance = 1e-4)
})
