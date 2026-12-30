# Test that the plot function has working default arguments
test_that("'plot_crew_survey' has valid default arguments", {
  expect_no_error(invisible(ecodata::plot_crew_survey()))
})

# Test that the plot function creates an object
test_that("'plot_crew_survey' creates an object", {
  expect_type(invisible(ecodata::plot_crew_survey()), "object")
})

# Test that the plot function has user-defined attributes
test_that("'plot_crew_survey' has user-defined attributes", {
  expect_gte(length(attributes(ecodata::plot_crew_survey)), 1)
  expect_no_match(
    names(attributes(ecodata::plot_crew_survey)),
    "srcref",
    all = FALSE
  )
})

# Test that the plot function has valid argument combinations
test_that("'plot_crew_survey' all argument combinations work", {
  expect_no_error(ecodata::create_all_plots(
    ecodata_name = "crew_survey",
    print = FALSE
  ))
})
