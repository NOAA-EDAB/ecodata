# Test that the dataset is a tibble
test_that("'cold_pool_gridded' is a tibble", {
  expect_true(tibble::is_tibble(ecodata::cold_pool_gridded))
})

# Test that the dataset has acceptable column names
test_that("'cold_pool_gridded' has acceptable column names", {
  expect_in(
    colnames(ecodata::cold_pool_gridded),
    c("Time", "Var", "Latitude", "Longitude", "Value", "EPU", "Units")
  )
})
