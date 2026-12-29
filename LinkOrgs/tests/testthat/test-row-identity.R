test_that("F1: every matching input row pair survives, including panel duplicates", {
  x <- data.frame(org=c("apple inc","apple inc","oracle"), year=c(2001,2002,2001))
  y <- data.frame(firm=c("apple inc","oracle","apple inc"), source_id=1:3)
  got <- LinkOrgs(x,y,by.x="org",by.y="firm",algorithm="fuzzy",MaxDist=0,
                  AveMatchNumberPerAlias=NULL,nCores=1,ReturnProgress=FALSE)
  expected <- merge(x,y,by.x="org",by.y="firm")
  expect_equal(nrow(got),5L)
  expect_equal(sort(paste(got$year,got$source_id)),sort(paste(expected$year,expected$source_id)))
})
test_that("F7: keep both original keys with a shared column name", {
  left <- data.frame(org="Apple Inc.")
  right <- data.frame(org=c("Apple","Orange"))
  run <- function(maximum) LinkOrgs(left,right,by="org",algorithm="fuzzy",MaxDist=maximum,
                                    nCores=1L,ReturnProgress=FALSE)
  hit <- run(.6)
  expect_equal(hit$org,"Apple Inc.")
  expect_equal(hit$org.y,"Apple")
  expect_identical(names(run(0)),names(hit))
  counts <- AssessMatchPerformance(left,right,hit,hit,by="org")
  expect_equal(counts[["TruePositives"]],1)
})
