# Test that the dataset is a tibble
test_that("'zooplankton_energy' is a tibble", {
  expect_true(tibble::is_tibble(ecodata::zooplankton_energy))
})

# Test that the dataset has acceptable column names
test_that("'zooplankton_energy' has acceptable column names", {
  expect_in(
    colnames(ecodata::zooplankton_energy),
    c("Time", "Var", "Value", "EPU", "Units")
  )
})
