test_that("F9: coordinates retain their precision across mixed tables", {
  x <- matrix(c(0,1), nrow=1)
  y <- matrix(c(.25,.75,.125,.875), nrow=2, byrow=TRUE)
  z <- pDistMatch_euclidean(x,y,ReturnProgress=FALSE)
  # Ratios do not depend on the chosen distance units.
  expect_gt(z$stringdist[1],0)
  expect_equal(z$stringdist[1],2*z$stringdist[2])
  expect_equal(pDistMatch_euclidean(y,x,ReturnProgress=FALSE)$stringdist,z$stringdist)
})
