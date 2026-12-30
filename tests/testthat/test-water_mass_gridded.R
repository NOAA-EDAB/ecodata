# Test that the dataset is a tibble
test_that("'water_mass_gridded' is a tibble", {
  expect_true(tibble::is_tibble(ecodata::water_mass_gridded))
})

# Test that the dataset has acceptable column names
test_that("'water_mass_gridded' has acceptable column names", {
  expect_in(
    colnames(ecodata::water_mass_gridded),
    c("Time", "Var", "Value", "EPU", "Longitude", "Latitude")
  )
})
