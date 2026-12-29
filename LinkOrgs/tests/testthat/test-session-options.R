test_that("F24: matching restores session options on success and failure", {
  old <- options(timeout=27L,LinkOrgs.quiet=NULL)
  on.exit(options(old))
  tbl <- data.frame(org="north")
  run <- function(q) LinkOrgs(tbl,tbl,by="org",algorithm="fuzzy",qgram=q,
                              MaxDist=0,nCores=1L,ReturnProgress=FALSE)
  expect_equal(run(2)$minDist,0)
  expect_equal(getOption("timeout"),27L)
  expect_null(getOption("LinkOrgs.quiet"))
  options(timeout=27L,LinkOrgs.quiet=TRUE)
  expect_error(run(0),"qgram")
  expect_equal(getOption("timeout"),27L)
  expect_true(getOption("LinkOrgs.quiet"))
})
