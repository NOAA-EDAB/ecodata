# Test that the plot function has working default arguments
test_that("'plot_extreme_events' has valid default arguments", {
  expect_no_error(invisible(ecodata::plot_extreme_events()))
})

# Test that the plot function creates an object
test_that("'plot_extreme_events' creates an object", {
  expect_type(invisible(ecodata::plot_extreme_events()), "object")
})

# Test that the plot function has user-defined attributes
test_that("'plot_extreme_events' has user-defined attributes", {
  expect_gte(length(attributes(ecodata::plot_extreme_events)), 1)
  expect_no_match(
    names(attributes(ecodata::plot_extreme_events)),
    "srcref",
    all = FALSE
  )
})

# Test that the plot function has valid argument combinations
test_that("'plot_extreme_events' all argument combinations work", {
  expect_no_error(ecodata::create_all_plots(
    ecodata_name = "extreme_events",
    print = FALSE
  ))
})
