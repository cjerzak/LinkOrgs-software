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
