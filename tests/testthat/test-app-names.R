# The names of the app's tabs, and "maturity class" instead of "development class".

text_of <- function(id, lang) {
  t <- i18n_table(system.file("extdata", "inputs", "i18n", "translations.csv", package = "optBuck"))
  t[[lang]][t$id == id & t$kind == "ui"]
}

test_that("the five tabs have the agreed names in English and Norwegian", {
  ids <- c("tab_stems", "tab_prices", "tab_simulator", "tab_tuning", "tab_check")
  expect_identical(vapply(ids, text_of, "", lang = "en", USE.NAMES = FALSE),
                   c("1 Stem data", "2 Bucking instructions", "3 Simulation", "4 Price tuning", "5 Bucking analysis"))
  expect_identical(vapply(ids, text_of, "", lang = "no", USE.NAMES = FALSE),
                   c("1 Stammedata", "2 Apteringsinstruks", "3 Simulering", "4 Pristilpasning", "5 Apteringsanalyse"))
})

test_that("help and messages refer to the tabs by their new names", {
  for (lang in c("en", "no")) {
    t <- i18n_table(system.file("extdata", "inputs", "i18n", "translations.csv", package = "optBuck"))[[lang]]
    expect_false(any(grepl("(^|[^0-9a-zA-Z])[13] (Stems|Stammer|Simulator)\\b|Stems tab", t)))
  }
  expect_match(text_of("help_use_1", "en"), "^1 Stem data:")
  expect_match(text_of("help_use_3", "no"), "^3 Simulering:")
  expect_match(text_of("need_stems", "no"), "under 1 Stammedata først")
})

test_that("it is the maturity class (hogstklasse), never the development class", {
  expect_identical(text_of("hkl_5", "en"), "HKL 5 - mature forest")
  expect_identical(text_of("lbl_maturity_class", "no"), "Hogstklasse")
  t <- i18n_table(system.file("extdata", "inputs", "i18n", "translations.csv", package = "optBuck"))
  expect_false(any(grepl("development class|utviklingsklasse", c(t$en, t$no), ignore.case = TRUE)))
  expect_false("development_class" %in% names(formals(select_nfi))[1:7])
  expect_true("maturity_class" %in% names(formals(select_nfi)))
})
