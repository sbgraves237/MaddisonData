test_that("MaddisonData", {
# Get the country for a countrycode (ISO): 
  GBR <- subset(MaddisonData, ISO=='GBR') 
  expect_equal(ncol(GBR), 4)
  expect_gt(nrow(GBR), 206)
  expect_equal(class(GBR), c('MaddisonData', "tbl_df", "tbl", "data.frame"))
})
