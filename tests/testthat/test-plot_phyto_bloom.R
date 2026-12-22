# Test that the plot function has working default arguments
test_that("'plot_phyto_bloom' has valid default arguments", {
  expect_no_error(invisible(ecodata::plot_phyto_bloom()))
})

# Test that the plot function creates an object
test_that("'plot_phyto_bloom' creates an object", {
  expect_type(invisible(ecodata::plot_phyto_bloom()), "object")
})

# Test that the plot function has user-defined attributes
test_that("'plot_phyto_bloom' has user-defined attributes", {
  expect_gte(length(attributes(ecodata::plot_phyto_bloom)), 1)
  expect_no_match(
    names(attributes(ecodata::plot_phyto_bloom)),
    "srcref",
    all = FALSE
  )
})

# Test that the plot function has valid argument combinations
test_that("'plot_phyto_bloom' all argument combinations work", {
  expect_no_error(ecodata::create_all_plots(
    ecodata_name = "phyto_bloom",
    print = FALSE
  ))
})
