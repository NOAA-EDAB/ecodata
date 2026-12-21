# Test that the dataset is a tibble
test_that("'extreme_events' is a tibble", {
  expect_true(tibble::is_tibble(ecodata::extreme_events))
})

# Test that the dataset has acceptable column names
test_that("'extreme_events' has acceptable column names", {
  expect_in(
    colnames(ecodata::extreme_events),
    c("Time", "Var", "Var_Group", "Value", "EPU", "Units")
  )
})
