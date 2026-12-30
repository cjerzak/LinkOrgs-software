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
test_that("F6: dotted names and conflicting columns retain their identities and types", {
  x <- data.frame(a=c("apple","orange"),fiscal.year=2001:2002,tax.xid=c(1,2),
                  rev=c(1,NA_real_),class.x=as.Date(c("2001-01-01","2002-01-01")))
  y <- data.frame(b=c("apple","orange"),rev=c(1,9),class.y=factor(c("a","b")))
  z <- LinkOrgs(x,y,by.x="a",by.y="b",algorithm="fuzzy",MaxDist=0,nCores=1,ReturnProgress=FALSE)
  expect_identical(z$fiscal.year,x$fiscal.year)
  expect_identical(z$tax.xid,x$tax.xid)
  expect_identical(z$rev.x,x$rev)
  expect_identical(z$rev.y,y$rev)
  expect_identical(z$class.x,x$class.x)
  expect_identical(z$class.y,y$class.y)
})

test_that("F6: distance-like inputs survive, with diagnostics disambiguated", {
  x <- data.frame(a="apple",stringdist="from source",minDist=2L)
  y <- data.frame(b="apple",minDist=3L)
  z <- LinkOrgs(x,y,by.x="a",by.y="b",algorithm="fuzzy",MaxDist=0,nCores=1,ReturnProgress=FALSE)
  expect_identical(z$stringdist.x,"from source")
  expect_identical(z$minDist.x,2L)
  expect_identical(z$minDist.y,3L)
  expect_equal(z$stringdist,0)
  expect_equal(z$minDist,0)
  expect_false(anyDuplicated(names(z))>0L)
})

test_that("F23: assess matching keys even if their names also occur on the other side", {
  x <- data.frame(a=c("apple","orange"),b=c(1,2))
  y <- data.frame(b=c("apple","orange"),a=c(3,4))
  z <- LinkOrgs(x,y,by.x="a",by.y="b",algorithm="fuzzy",MaxDist=0,nCores=1L,ReturnProgress=FALSE)
  truth <- data.frame(a=x$a,b=y$b)
  out <- AssessMatchPerformance(x,y,z,truth,by.x="a",by.y="b")
  expect_equal(out[["TruePositives"]],2)
  expect_equal(out[["TrueNegatives"]],2)
})

test_that("F23: assess both keys in a fuzzy wrapper with overlapping names", {
  x <- data.frame(org=c("apple","orange"))
  z <- pFuzzyMatch_discrete(x=x,y=x,by.x="org",by.y="org",MaxDist=0,ReturnProgress=FALSE)
  out <- AssessMatchPerformance(x,x,z,x,by="org")
  expect_equal(out[["TruePositives"]],2)
})
