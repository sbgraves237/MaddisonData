test_that("tstOcCh", {
  year=c(11:20, 31:40)
  tOC <- data.frame(year=year, dyr=c(1, diff(year)), y0=0, 
                    y1=c(rep(1, 10), 1:10), y5=c(rep(5, 10), 1:10))
  set.seed(1)
  tOC$y0.1 <- (tstOcCh$y0 + 0.1*rnorm(20))
  tOC$y0.9 <- (tstOcCh$y0 + 0.9*rnorm(20))
  tOC$y1.1 <- (tstOcCh$y1 + 0.1*rnorm(20))
  tOC$y1.9 <- (tstOcCh$y1 + 0.9*rnorm(20))
  tOC$y5.1 <- (tstOcCh$y5 + 0.1*rnorm(20))
  tOC$y5.9 <- (tstOcCh$y5 + 0.9*rnorm(20))
  
  expect_equal(tOC, tstOcCh)
})
