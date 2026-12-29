test_that("F18: explicit distance takes precedence over implicit calibration", {
  x <- data.frame(a=c("apple","oracle"))
  y <- data.frame(b=c("apple","orange"))
  direct <- LinkOrgs(x,y,by.x="a",by.y="b",algorithm="fuzzy",
                     MaxDist=0,ReturnProgress=FALSE,nCores=1L)
  expect_equal(nrow(direct),1L)
  expect_equal(direct$stringdist,0)
  both <- LinkOrgs(x,y,by.x="a",by.y="b",algorithm="fuzzy",MaxDist=0,
                   AveMatchNumberPerAlias=10,nCores=1,ReturnProgress=FALSE)
  expect_equal(nrow(both),4L)
})
