test_that("F1: every matching input row pair survives, including panel duplicates", {
  x <- data.frame(org=c("apple inc","apple inc","oracle"), year=c(2001,2002,2001))
  y <- data.frame(firm=c("apple inc","oracle","apple inc"), source_id=1:3)
  got <- LinkOrgs(x,y,by.x="org",by.y="firm",algorithm="fuzzy",MaxDist=0,
                  AveMatchNumberPerAlias=NULL,nCores=1,ReturnProgress=FALSE)
  expected <- merge(x,y,by.x="org",by.y="firm")
  expect_equal(nrow(got),5L)
  expect_equal(sort(paste(got$year,got$source_id)),sort(paste(expected$year,expected$source_id)))
})
