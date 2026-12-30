test_that("F12: a check-time core cap preserves all rows in order", {
  old <- Sys.getenv("_R_CHECK_LIMIT_CORES_",unset=NA_character_)
  on.exit(if (is.na(old)) Sys.unsetenv("_R_CHECK_LIMIT_CORES_") else Sys.setenv("_R_CHECK_LIMIT_CORES_"=old))
  Sys.setenv("_R_CHECK_LIMIT_CORES_"="true")
  x <- data.frame(org=paste("company number",1:60))
  run <- function(k) pDistMatch_discrete(x,x,by="org",MaxDist=0,nCores=k)
  expect_equal(run(4L),run(1L))
})

test_that("F15: workers above table size and the sequential cutoff preserve order", {
  for (n in c(50L,51L,52L,55L)) {
    x <- data.frame(org=paste("company number",seq_len(n)))
    run <- function(k) pDistMatch_discrete(x,x,by="org",MaxDist=0,nCores=k)
    expect_equal(run(62L),run(1L))
  }
  for (k in c(0,-1,NA,Inf,1.5))
    expect_error(run(k),"nCores")
})
