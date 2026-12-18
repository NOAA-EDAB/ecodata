# Test that the dataset is a tibble
test_that("'communities_at_sea' is a tibble", {
  expect_true(tibble::is_tibble(ecodata::communities_at_sea))
})

# Test that the dataset has acceptable column names
test_that("'communities_at_sea' has acceptable column names", {
  expect_in(
    colnames(ecodata::communities_at_sea),
    c(
      "Time",
      "Var",
      "Var_Group",
      "Var_Answer",
      "State",
      "Value",
      "EPU",
      "Units"
    )
  )
})
