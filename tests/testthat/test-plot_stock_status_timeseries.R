# Test that the plot function has working default arguments
test_that("'plot_stock_status_timeseries' has valid default arguments", {
  expect_no_error(invisible(ecodata::plot_stock_status_timeseries()))
})

# Test that the plot function creates an object
test_that("'plot_stock_status_timeseries' creates an object", {
  expect_type(invisible(ecodata::plot_stock_status_timeseries()), "object")
})

# Test that the plot function has user-defined attributes
test_that("'plot_stock_status_timeseries' has user-defined attributes", {
  expect_gte(length(attributes(ecodata::plot_stock_status_timeseries)), 1)
  expect_no_match(
    names(attributes(ecodata::plot_stock_status_timeseries)),
    "srcref",
    all = FALSE
  )
})

# Test that the plot function has valid argument combinations
test_that("'plot_stock_status_timeseries' all argument combinations work", {
  expect_no_error(ecodata::create_all_plots(
    ecodata_name = "stock_status_timeseries",
    print = FALSE
  ))
})
