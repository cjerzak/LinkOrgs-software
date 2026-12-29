test_that("F14: a 50000 by 50000 universe counts exactly and selects workers safely", {
  id <- as.character(seq_len(50000L))
  x <- data.frame(a=id)
  y <- data.frame(b=id)
  pairs <- data.frame(a="1",b="1")
  result <- AssessMatchPerformance(x,y,pairs,pairs,by.x="a",by.y="b")
  expect_equal(unname(result["TrueNegatives"]),2500000000-1)
  # Intercept before any pair materialization. Only test the scheduler here.
  testthat::local_mocked_bindings(pFuzzyMatch_discrete=function(nCores,...) {
    stopifnot(is.finite(nCores),nCores >= 1)
    stop("valid worker count")
  },.package="LinkOrgs")
  expect_error(LinkOrgs(x,y,by.x="a",by.y="b",algorithm="fuzzy",ReturnProgress=FALSE),
               "valid worker count")
})
test_that("F16: deduplicate each side independently without dropping dimensions", {
  x <- data.frame(a=c("p","q"))
  y <- data.frame(b=c("r","s"))
  pairs <- data.frame(a=c("p","p","q"),b=c("r","r","s"))
  run <- function(z,t) unname(AssessMatchPerformance(x,y,z,t,by.x="a",by.y="b"))
  expect_equal(run(pairs[0,],pairs),c(0,0,2,2,0))
  expect_equal(run(pairs[1:2,],pairs[1:2,]),c(1,0,0,3,1))
  expect_equal(run(pairs,pairs[0,]),c(0,2,0,2,2))
})

test_that("F16: delimiters and a literal NA cannot conflate different pairs", {
  z <- data.frame(a=c("a___b","a","other","a____LINKED____b","a"),
                  b=c("c","b___c","e","d","b____LINKED____d"))
  got <- AssessMatchPerformance(z["a"],z["b"],z,z,by.x="a",by.y="b")
  expect_equal(got[["TruePositives"]],5)
  got <- AssessMatchPerformance(z["a"],z["b"],z[4,],z[5,],by.x="a",by.y="b")
  expect_equal(got[["TruePositives"]],0)
})

test_that("F16: missing keys and literal NA are separate when present in the universe", {
  z <- data.frame(a=c(NA_character_,"NA"), b="r")
  got <- AssessMatchPerformance(z["a"],z["b"],z,z,by.x="a",by.y="b")
  expect_equal(got[["TruePositives"]],2)
  expect_equal(got[["TrueNegatives"]],0)
})
test_that("F17: invalid predictions or truth cannot produce negative true negatives", {
  x <- data.frame(a="p")
  y <- data.frame(b="r")
  good <- data.frame(a="p",b="r")
  bad <- data.frame(a=c("p","u","v"),b=c("r","u","v"))
  run <- function(z,t) AssessMatchPerformance(x,y,z,t,by.x="a",by.y="b")
  expect_error(run(good,bad),"z_true.*outside")
  expect_error(run(bad,good),"z.*outside")
  expect_error(run(good,data.frame(a="p",b="other")),"z_true.*outside")
})
