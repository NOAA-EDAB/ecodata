# Test that the dataset is a tibble
test_that("'hms_rec_effort' is a tibble", {
  expect_true(tibble::is_tibble(ecodata::hms_rec_effort))
})

# Test that the dataset has acceptable column names
test_that("'hms_rec_effort' has acceptable column names", {
  expect_in(
    colnames(ecodata::hms_rec_effort),
    c("Time", "Var", "Value", "EPU", "Units")
  )
})