# Test that the dataset is a tibble
test_that("'phyto_bloom' is a tibble", {
  expect_true(tibble::is_tibble(ecodata::phyto_bloom))
})

# Test that the dataset has acceptable column names
test_that("'phyto_bloom' has acceptable column names", {
  expect_in(
    colnames(ecodata::phyto_bloom),
    c("Time", "Var", "Var_Season", "Value", "EPU", "Units")
  )
})
