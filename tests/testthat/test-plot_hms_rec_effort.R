# Test that the plot function has working default arguments
test_that("'plot_hms_rec_effort' has valid default arguments", {
  expect_no_error(invisible(ecodata::plot_hms_rec_effort()))
})

# Test that the plot function creates an object
test_that("'plot_hms_rec_effort' creates an object", {
  expect_type(invisible(ecodata::plot_hms_rec_effort()), "object")
})

# Test that the plot function has user-defined attributes
test_that("'plot_hms_rec_effort' has user-defined attributes", {
  expect_gte(length(attributes(ecodata::plot_hms_rec_effort)), 1)
  expect_no_match(
    names(attributes(ecodata::plot_hms_rec_effort)),
    "srcref",
    all = FALSE
  )
})

# Test that the plot function has valid argument combinations
test_that("'plot_hms_rec_effort' all argument combinations work", {
  expect_no_error(ecodata::create_all_plots(
    ecodata_name = "hms_rec_effort",
    print = FALSE
  ))
})