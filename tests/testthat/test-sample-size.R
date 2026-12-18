test_that("silv_sample_size_simple converges and returns SimpleSampleSize S7 object", {
  x <- c(10, 12, 15, 11, 14, 13, 10, 11)

  # plot_size = 500 m^2, total_area = 10 ha (100,000 m^2)
  res <- silv_sample_size_simple(x, plot_size = 500, total_area = 10 * 1e4, quiet = TRUE)

  expect_true(inherits(res, "S7_object"))
  expect_true(res@sampling_res$min_plots > 1)

  # tiny area early-exit returns numeric 1
  res_tiny <- silv_sample_size_simple(x, plot_size = 500, total_area = 10, quiet = TRUE)
  expect_equal(res_tiny, 1)

  # error condition: negative area
  expect_error(silv_sample_size_simple(x, plot_size = 500, total_area = -10, quiet = TRUE))
})

test_that("silv_sample_size_stratified converges and returns StratifiedSampleSize S7 object", {
  df <- data.frame(
    strata_id = rep(c("A", "B"), each = 4),
    vol = c(10, 18, 25, 11, 20, 35, 45, 23),
    area = rep(c(50000, 100000), each = 4)
  )

  res <- silv_sample_size_stratified(
    data = df,
    x = vol,
    strata = strata_id,
    total_area = area,
    plot_size = 500,
    quiet = TRUE
  )
  expect_true(inherits(res, "S7_object"))
  expect_true(is.data.frame(res@results))
  expect_true(all(res@results$n >= 1))

  # test method proportional
  res_prop <- silv_sample_size_stratified(
    data = df,
    x = vol,
    strata = strata_id,
    total_area = area,
    plot_size = 500,
    method = "prop",
    quiet = TRUE
  )
  expect_true(inherits(res_prop, "S7_object"))

  # test non-"area" total_area column name (regression guard)
  df_custom <- data.frame(
    strata_id = rep(c("A", "B"), each = 4),
    vol = c(10, 18, 25, 11, 20, 35, 45, 23),
    stand_area = rep(c(50000, 100000), each = 4)
  )
  res_custom <- silv_sample_size_stratified(
    data = df_custom,
    x = vol,
    strata = strata_id,
    total_area = stand_area,
    plot_size = 500,
    quiet = TRUE
  )
  expect_true(inherits(res_custom, "S7_object"))

  # edge case: tiny area triggers sample-size <= strata warning
  df_tiny <- data.frame(
    strata_id = rep(c("A", "B"), each = 4),
    vol = c(10, 12, 15, 11, 20, 22, 25, 23),
    area = rep(c(5, 10), each = 4)
  )
  expect_warning(
    res_tiny <- silv_sample_size_stratified(
      data = df_tiny,
      x = vol,
      strata = strata_id,
      total_area = area,
      plot_size = 500,
      quiet = TRUE
    ),
    regexp = "estimated sample size"
  )
  expect_true(is.data.frame(res_tiny))
})
