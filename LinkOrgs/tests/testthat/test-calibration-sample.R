test_that("F3: calibrate on the complete sample, including pairs sharing no trigram", {
  x <- data.frame(a=c("aba","redwood","ford","bean"))
  y <- data.frame(b=c("bab","redwood","nexus","branch"))
  v <- stringdist::stringdistmatrix(x$a,y$b,method="jaccard",q=2,nthread=1)
  set.seed(3)
  actual <- GetCalibratedDistThres(x,y,"a","b",AveMatchNumberPerAlias=2,
                                  mode="discrete",ReturnProgress=FALSE)
  expect_equal(actual,as.numeric(quantile(v,2/sqrt(16),type=7)))
  expect_equal(GetCalibratedDistThres(x,y,"a","b",AveMatchNumberPerAlias=10,
                                      mode="discrete",ReturnProgress=FALSE),max(v))
})
test_that("F3: short names and missing names have different calibration semantics", {
  a <- data.frame(x="a")
  b <- data.frame(y=c("abc","ab",NA_character_))
  for (i in 1:4) {
    set.seed(i)
    threshold <- GetCalibratedDistThres(a,b,"x","y",AveMatchNumberPerAlias=sqrt(3)/2,
                                        mode="discrete",qgram=3,ReturnProgress=FALSE)
    expect_equal(threshold,0.5)
  }
})
