test_that("F19: wrappers retain column names for one-column inputs", {
  x <- data.frame(firm=c("apple","orange"))
  y <- data.frame(alias=c("apple","pear"))
  for (threshold in c(0, -1)) {
    a <- pFuzzyMatch_discrete(x=x,y=y,by.x="firm",by.y="alias",MaxDist=threshold)
    b <- pFuzzyMatch_euclidean(x=x,y=y,embedx=diag(2),embedy=diag(2),
                               MaxDist=threshold,ReturnProgress=FALSE)
    expect_named(a,c("firm","alias","stringdist"))
    expect_named(b,c("firm","alias","stringdist"))
  }
})
