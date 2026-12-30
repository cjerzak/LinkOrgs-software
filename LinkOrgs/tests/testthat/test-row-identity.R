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

test_that("outer joins retain unmatched rows without changing any matched pairs", {
  x <- data.frame(org=c("Acme","Acme","Pine","Pine",NA), id=1:5,
                  date=as.Date("2025-01-01")+0:4, minDist=11:15)
  y <- data.frame(org=c("Acme","Acme","Oak",NA), id=1:4, group=factor(1:4))
  run <- function(...) LinkOrgs(x,y,by="org",algorithm="fuzzy",MaxDist=0,
                                 ReturnDiagnostics=TRUE,ReturnProgress=FALSE,...)
  inner <- run()
  left <- run(join="left")
  right <- run(join="right")
  full <- run(join="full")
  expect_identical(run(join="inner"),inner)
  expect_equal(nrow(inner),4L)
  for (z in list(left,right,full))
    expect_identical(z[!is.na(z$minDist), , drop=FALSE],inner)

  expect_identical(left$id.x,c(inner$id.x,3:5))
  expect_identical(right$id.y,c(inner$id.y,3:4))
  expect_identical(full$id.x,c(left$id.x,NA_integer_,NA_integer_))
  expect_identical(full$id.y,c(left$id.y,3:4))
  expect_identical(full$org,x$org[full$id.x])
  expect_identical(full$org.y,y$org[full$id.y])
  expect_identical(full$date,x$date[full$id.x])
  expect_identical(full$group,y$group[full$id.y])
  expect_identical(full$minDist.x,x$minDist[full$id.x])
  diagnostics <- c("minDist","stringdist","XYref__ID","UniversalMatchCol")
  expect_true(all(is.na(full[5:9,diagnostics])))
  expect_error(run(join="outer"),"inner.*left.*right.*full")
})

test_that("outer joins handle no matches and either or both inputs empty", {
  x <- data.frame(org=c("apple","orange"))
  y <- data.frame(org="pear")
  sizes <- function(x,y) {
    vapply(c("inner","left","right","full"), function(join) {
      nrow(LinkOrgs(x,y,by="org",algorithm="fuzzy",MaxDist=0,
                    join=join,ReturnProgress=FALSE))
    }, integer(1), USE.NAMES=FALSE)
  }
  expect_equal(sizes(x,y),c(0,2,1,3))
  expect_equal(sizes(x[0,,drop=FALSE],y),c(0,0,1,1))
  expect_equal(sizes(x,y[0,,drop=FALSE]),c(0,2,0,2))
  expect_equal(sizes(x[0,,drop=FALSE],y[0,,drop=FALSE]),rep(0,4))
})

test_that("embeddings can distinguish matched and unmatched rows with the same name", {
  x <- data.frame(name=c("Acme","Acme"),year=2020:2021)
  y <- data.frame(alias="ACME Inc")
  z <- LinkOrgs(x,y,by.x="name",by.y="alias",join="left",
                embedx=matrix(c(5,0),ncol=1),embedy=matrix(0),MaxDist=0,
                ReturnProgress=FALSE)
  expect_identical(z$year,c(2021L,2020L))
  expect_identical(z$alias,y$alias[c(1L,NA_integer_)])
  expect_equal(z$minDist,c(0,NA))
})
