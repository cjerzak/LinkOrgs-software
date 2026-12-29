test_that("F12: a check-time core cap preserves all rows in order", {
  old <- Sys.getenv("_R_CHECK_LIMIT_CORES_",unset=NA_character_)
  on.exit(if (is.na(old)) Sys.unsetenv("_R_CHECK_LIMIT_CORES_") else Sys.setenv("_R_CHECK_LIMIT_CORES_"=old))
  Sys.setenv("_R_CHECK_LIMIT_CORES_"="true")
  x <- data.frame(org=paste("company number",1:60))
  run <- function(k) pDistMatch_discrete(x,x,by="org",MaxDist=0,nCores=k)
  expect_equal(run(4L),run(1L))
})
