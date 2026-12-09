test_that("a harvester file becomes a scenario and a product instruction", {
  sc <- hpr_instructions(fixture("hpr_example_synthetic.hpr"))
  expect_true(sc$ok)
  expect_true(any(grepl("^Gran sagt.mmer$", sc$defs$Name)))
  out <- write_pin(sc, tempfile(fileext = ".pin"))
  expect_true(out$ok)
  expect_true(file.exists(out$path))
})

test_that("measured stems are bucked and written back as .hpr", {
  skip_if_not_installed("taperNOR")
  f <- fixture("hpr_check_synthetic.hpr")
  r <- buck_hpr(f, workers = 1)
  expect_gt(nrow(r$selected_logs_all), 0L)
  expect_true(all(r$selected_logs_all$value_nok >= 0))
  out <- tempfile(fileext = ".hpr")
  w <- write_hpr(r, f, out)
  expect_true(w$ok)
  txt <- paste(readLines(out, warn = FALSE), collapse = "")
  expect_false(grepl("StemCoordinates|Latitude", txt))
})

test_that("texts exist in both languages", {
  expect_equal(tr("tab_check", lang = "no"), "5 Apteringsanalyse")
  expect_equal(tr("tab_check", lang = "en"), "5 Bucking analysis")
  tb <- i18n_table()
  expect_false(any(!nzchar(tb$en)))
  expect_false(any(!nzchar(tb$no)))
})

test_that("a stem without any log is exported as one unclassified log over its measured length", {
  pv <- list(diameterPosition = seq(0L, 390L, 10L), DiameterValue = seq(200, 161, -1), DiameterValueUB = seq(190, 151, -1))
  L <- data.frame(StartPos = numeric(0), StopPos = numeric(0), ProductKey = character(0), price_volume_m3 = numeric(0))
  x <- .hpr_export_logs(L, pv, character(0))
  expect_equal(x$n_gap_logs, 1L)
  doc <- xml2::read_xml(paste0("<s>", x$xml, "</s>"))
  expect_equal(xml2::xml_text(xml2::xml_find_all(doc, "//Log/ProductKey")), "999999")
  expect_equal(xml2::xml_text(xml2::xml_find_all(doc, "//LogLength")), "390")
})

test_that("write_hpr() stops on a result without .hpr stems", {
  skip_if_not_installed("taperNOR")
  f <- fixture("hpr_check_synthetic.hpr")
  r <- buck_stem(dbh_cm = 28, height_m = 22)
  out <- tempfile(fileext = ".hpr")
  expect_error(write_hpr(r, f, out), "needs a result bucked from the stems")
  expect_error(write_hpr(list(), f, out), "is not a bucking result")
  expect_false(file.exists(out))
  expect_error(write_hpr(buck_hpr(f, workers = 1), fixture("hpr_tuning_synthetic.hpr"), out),
               "none of the result's stems")
  expect_false(file.exists(out))
})

test_that("the NFI cache folder is set by optbuck.cache_dir; the old spelling still works with a message", {
  old <- options(optbuck.cache_dir = "a/new", optBuck.cache_dir = NULL); on.exit(options(old))
  expect_silent(expect_equal(nfi_cache_dir(), "a/new"))
  options(optbuck.cache_dir = NULL, optBuck.cache_dir = "an/old")
  .nfi_option_state$told <- FALSE
  expect_message(expect_equal(nfi_cache_dir(), "an/old"), "deprecated")
  expect_silent(nfi_cache_dir())                                   # once per session
  options(optbuck.cache_dir = "a/new")
  expect_equal(nfi_cache_dir(), "a/new")
})
