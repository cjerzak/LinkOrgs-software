test_that("F9: coordinates retain their precision across mixed tables", {
  x <- matrix(c(0,1), nrow=1)
  y <- matrix(c(.25,.75,.125,.875), nrow=2, byrow=TRUE)
  z <- pDistMatch_euclidean(x,y,ReturnProgress=FALSE)
  # Ratios do not depend on the chosen distance units.
  expect_gt(z$stringdist[1],0)
  expect_equal(z$stringdist[1],2*z$stringdist[2])
  expect_equal(pDistMatch_euclidean(y,x,ReturnProgress=FALSE)$stringdist,z$stringdist)
})
test_that("F5: the default embedding score uses unsmoothed root mean square units", {
  x <- matrix(c(0,0),1)
  y <- rbind(c(0,0),c(3,4),c(1,1),c(300,300))
  run <- function() pDistMatch_euclidean(x,y,ReturnProgress=FALSE)
  expect_equal(run()$stringdist,c(0,sqrt(12.5),1,300))
  expect_equal(pDistMatch_euclidean(x,y,MaxDist=1,ReturnProgress=FALSE)$iy,c(1,3))
  expect_error(pDistMatch_euclidean(x,matrix(1,1,4),ReturnProgress=FALSE),"dimension")
  expect_error(pDistMatch_euclidean(matrix(numeric(),1,0),matrix(numeric(),1,0),
                                    ReturnProgress=FALSE),"dimension")
})

test_that("F5: ambient backend variables cannot alter the default metric", {
  # Simulate a caller who previously initialized an ML model in this session.
  env <- new.env(parent=environment(pDistMatch_euclidean))
  env$jax <- env$jnp <- env$np <- list()
  fn <- pDistMatch_euclidean
  environment(fn) <- env
  expect_equal(fn(matrix(0,1,2),matrix(1,1,2),ReturnProgress=FALSE)$stringdist,1)
})
