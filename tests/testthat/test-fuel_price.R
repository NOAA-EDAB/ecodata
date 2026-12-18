# Test that the dataset is a tibble
test_that("'fuel_price' is a tibble", {
  expect_true(tibble::is_tibble(ecodata::fuel_price))
})

# Test that the dataset has acceptable column names
test_that("'fuel_price' has acceptable column names", {
  expect_in(
    colnames(ecodata::fuel_price),
    c("Time", "Var", "Value", "EPU", "Units")
  )
})
