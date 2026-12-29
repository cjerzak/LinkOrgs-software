test_that("F2: every threshold hit is returned including exact boundary, short and disjoint names", {
  for (pair in list(list("aba","bab","jaccard",0),list("ibm","ibn","osa",1),
                    list("a","b","jaccard",0),list("","b","jaccard",0),
                    list("三菱","三菱商事","jaccard",1))) {
    got <- pDistMatch_discrete(data.frame(org=pair[[1]]),data.frame(org=pair[[2]]),
                               by="org",DistanceMeasure=pair[[3]],MaxDist=pair[[4]])
    expect_equal(nrow(got),1L)
  }
  x <- data.frame(org=c("apple","orange",NA_character_))
  y <- data.frame(org=c("zz","qq"))
  expect_equal(nrow(pDistMatch_discrete(x,y,by="org",MaxDist=Inf)),4L)
})

test_that("F2: compare both table orders and several q values to individual stringdist calls", {
  a <- c("","a","b","ab","aba","bab","baab","aaaa","三菱","école",NA_character_,
         paste0(strrep("a",103),"xyz"))
  b <- c("abc","a","bab","aba","xyz","aaa","三菱商事","écoles",NA_character_)
  for (q in 1:3) for (threshold in c(0,.5,1)) for (rev in c(FALSE,TRUE)) {
    x <- if (rev) b else a
    y <- if (rev) a else b
    z <- pDistMatch_discrete(data.frame(x=x),data.frame(y=y),by.x="x",by.y="y",
                             qgram=q,MaxDist=threshold)
    grid <- expand.grid(i=seq_along(x),j=seq_along(y))
    gold <- mapply(function(i,j) stringdist::stringdist(x[i],y[j],method="jaccard",q=q,nthread=1L),
                   grid$i,grid$j)
    indices <- z$ix + length(x)*(z$iy-1)
    expect_equal(sort(indices),which(gold <= threshold))
    expect_equal(z$stringdist,unname(gold[indices]))
  }
})

test_that("F2: the overlap bound includes the exact half boundary despite repeats", {
  a <- c("abcd","abababab","aabbc","aba","a","","abccd",NA_character_)
  b <- c("ab","aaac","aabbccdd","d","abc","abcd","",NA_character_)
  for (q in 1:4) {
    inds <- expand.grid(i=seq_along(a),j=seq_along(b))
    gold <- mapply(function(i,j) stringdist::stringdist(a[i],b[j],method="jaccard",q=q,nthread=1L),
                   inds$i,inds$j)
    for (threshold in c(.49999,.5,.50001,.8)) {
      z <- pDistMatch_discrete(data.frame(a),data.frame(b),by.x="a",by.y="b",
                                qgram=q,MaxDist=threshold)
      ids <- z$ix + length(a)*(z$iy-1)
      expect_equal(sort(ids),which(gold <= threshold))
      expect_equal(z$stringdist,unname(gold[ids]))
    }
  }
})
