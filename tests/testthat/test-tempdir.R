# R's session temp folder can disappear while R runs (a clean-up of the machine, a closed remote session).
# The next run must still work, in this process and on the parallel workers.

test_that("a run still works after the session temp folder has been deleted", {
  skip_if_not_installed("taperNOR")
  td <- tempdir()
  unlink(td, recursive = TRUE)
  expect_false(dir.exists(td))
  r <- buck_stem(c(28, 34), c(22, 25), "spruce")             # writes a temporary price file
  expect_gt(nrow(r$selected_logs_all), 0L)
  expect_true(dir.exists(td))

  unlink(td, recursive = TRUE)
  x <- bucking_check(fixture("hpr_check_synthetic.hpr"))      # the same for the bucking check
  expect_true(x$ok)
  expect_true(dir.exists(td))

  unlink(td, recursive = TRUE)
  expect_identical(ensure_tempdir(), td)                      # the helper alone recreates it
  expect_true(dir.exists(td))
})

test_that("the parallel workers recreate their own temp folder", {
  skip_if_not_installed("taperNOR")
  skip_if_not_installed("future")
  old_plan <- future::plan(); on.exit(future::plan(old_plan), add = TRUE)
  p <- bucking_check(fixture("hpr_check_synthetic.hpr"), stage = "prepare")
  .ensure_plan(2L)
  g <- .buck_chunk_globals(p$job, 2L)[[1L]]
  # a chunk that first removes its worker's session temp folder, then bucks: the folder is back afterwards
  expr <- quote({
    unlink(tempdir(), recursive = TRUE)
    gone <- !dir.exists(tempdir())
    out <- core$.buck_trees(pv_c, td_c, prep, stump, step)
    list(gone = gone, back = dir.exists(tempdir()), n = length(out$runs[[1L]]$rows))
  })
  v <- future::value(.chunk_future(expr, g))
  expect_true(v$gone)
  expect_true(v$back)
  expect_gt(v$n, 0L)
  # a whole bucking over two workers after both have lost theirs gives the result of a run without losses
  nuke <- lapply(1:2, function(i) future::future({ unlink(tempdir(), recursive = TRUE); Sys.sleep(2); TRUE }, seed = NULL))
  invisible(lapply(nuke, future::value))
  b2 <- buck_job(p$job, workers = 2L)
  b1 <- buck_job(p$job, workers = 1L)
  expect_equal(finish_job(p$job, b2)$tree_summary$total_value_nok, finish_job(p$job, b1)$tree_summary$total_value_nok)
})
