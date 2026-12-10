# Test that the dataset is a tibble
test_that("'water_mass' is a tibble", {
  expect_true(tibble::is_tibble(ecodata::water_mass))
})

# Test that the dataset has acceptable column names
test_that("'water_mass' has acceptable column names", {
  expect_in(
    colnames(ecodata::water_mass),
    c("Time", "Var", "Value", "EPU", "Units", "Var_Group")
  )
})
