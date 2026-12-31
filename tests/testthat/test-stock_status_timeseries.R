# Test that the dataset is a tibble
test_that("'stock_status_timeseries' is a tibble", {
  expect_true(tibble::is_tibble(ecodata::stock_status_timeseries))
})

# Test that the dataset has acceptable column names
test_that("'stock_status_timeseries' has acceptable column names", {
  expect_in(
    colnames(ecodata::stock_status_timeseries),
    c(
      "Time",
      "Var",
      "Var_Group",
      "Var_Stock",
      "Jurisdiction",
      "Value",
      "EPU",
      "Units"
    )
  )
})
