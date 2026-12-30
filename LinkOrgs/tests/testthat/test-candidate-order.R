test_that("F8: candidate selection is symmetric on the same pair", {
  a <- "international business machines corporation of america"
  b <- "ica zz"
  run <- function(x,y) pDistMatch_discrete(data.frame(x=x),data.frame(y=y),
    by.x="x",by.y="y",MaxDist=1,ReturnProgress=FALSE)
  expect_equal(run(a,b),run(b,a))
  expect_equal(nrow(run(a,b)),1L)
  expect_equal(run(c(a,"qqqqq"),b)$stringdist,run(a,c(b,"qqqqq"))$stringdist)
})
