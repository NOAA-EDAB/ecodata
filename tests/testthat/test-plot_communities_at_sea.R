# Test that the plot function has working default arguments
test_that("'plot_communities_at_sea' has valid default arguments", {
  expect_no_error(invisible(ecodata::plot_communities_at_sea()))
})

# Test that the plot function creates an object
test_that("'plot_communities_at_sea' creates an object", {
  expect_type(invisible(ecodata::plot_communities_at_sea()), "object")
})

# Test that the plot function has user-defined attributes
test_that("'plot_communities_at_sea' has user-defined attributes", {
  expect_gte(length(attributes(ecodata::plot_communities_at_sea)), 1)
  expect_no_match(
    names(attributes(ecodata::plot_communities_at_sea)),
    "srcref",
    all = FALSE
  )
})

# Test that the plot function has valid argument combinations
test_that("'plot_communities_at_sea' all argument combinations work", {
  expect_no_error(ecodata::create_all_plots(
    ecodata_name = "communities_at_sea",
    print = FALSE
  ))
})
