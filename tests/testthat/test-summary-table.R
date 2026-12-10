test_that("the summary table header and the percentage-point unit are translated", {
  expect_equal(tr("sum_col_diff", lang = "en"), "B \u2212 A")
  expect_equal(tr("sum_col_diff", lang = "no"), "B \u2212 A")
  expect_equal(tr("unit_pp", lang = "en"), "pp")
  expect_equal(tr("unit_pp", lang = "no"), "%-poeng")
  # the rows that are shares in percent are rows of summary_comparison()
  expect_identical(SUMMARY_SHARE_IDS, "sawlog_share")
})
