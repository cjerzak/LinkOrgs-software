# Keep tests offline and exercise the real directory loading and combination.
tiny_directory <- function(aliases, ids) {
  root <- tempfile("linkorgs-test-")
  folder <- file.path(root, "Directory_markov", "directory_data_markov")
  dir.create(folder, recursive=TRUE)
  directory <- data.frame(alias_name=aliases, canonical_id=ids, stringsAsFactors=FALSE)
  directory_trigrams <- LinkOrgs:::trigram_index(directory$alias_name, "alias_id")
  save(directory, file=file.path(folder, "LinkIt_directory_markov.Rdata"))
  save(directory_trigrams, file=file.path(folder, "LinkIt_directory_markov_trigrams.Rdata"))
  root
}

network_link <- function(x, y, cache, ...) {
  old <- Sys.getenv("LINKORGS_CACHE_DIR", unset=NA_character_)
  on.exit(if (is.na(old)) Sys.unsetenv("LINKORGS_CACHE_DIR") else Sys.setenv(LINKORGS_CACHE_DIR=old))
  Sys.setenv(LINKORGS_CACHE_DIR=cache)
  LinkOrgs(x, y, by.x="a", by.y="b", algorithm="markov", nCores=1,
           AveMatchNumberPerAlias=NULL, AveMatchNumberPerAlias_network=NULL,
           ReturnProgress=FALSE, ...)
}

test_that("F13: every alias-community link survives regardless of directory order", {
  for (ids in list(c("A","B","B"), c("B","A","B"))) {
    cache <- tiny_directory(c("Apex.","apex","summit"),ids)
    on.exit(unlink(cache,recursive=TRUE),add=TRUE)
    z <- network_link(data.frame(a="apex"),data.frame(b="summit"),cache,
                      MaxDist=0,MaxDist_network=0)
    expect_equal(nrow(z),1L)
    expect_equal(z$minDist,0)
  }
})

test_that("F18: an explicit network cutoff disables implicit directory calibration", {
  cache <- tiny_directory(c("apex holdings","summit"),c("A","A"))
  old <- Sys.getenv("LINKORGS_CACHE_DIR",unset=NA_character_)
  on.exit({
    unlink(cache,recursive=TRUE)
    if (is.na(old)) Sys.unsetenv("LINKORGS_CACHE_DIR") else Sys.setenv(LINKORGS_CACHE_DIR=old)
  })
  Sys.setenv(LINKORGS_CACHE_DIR=cache)
  z <- LinkOrgs(data.frame(a="apex"), data.frame(b="summit"), by.x="a",by.y="b",
                algorithm="markov",MaxDist=0,MaxDist_network=0,ReturnProgress=FALSE,nCores=1L)
  expect_equal(nrow(z),0L)
})

test_that("network score uses actual evidence for equal, positive link distances", {
  cache <- tiny_directory(c("north aaa","south aaa"),c("A","A"))
  on.exit(unlink(cache,recursive=TRUE),add=TRUE)
  z <- network_link(data.frame(a="north aab"),data.frame(b="south aab"),
                    cache,MaxDist=0,MaxDist_network=.4)
  d <- stringdist::stringdist("north aaa","north aab",method="jaccard",q=2)
  expect_gt(d,0)
  expect_equal(nrow(z),1L)
  expect_equal(z$minDist,1.5*d)
})

test_that("F21: take the best community for each row pair and retain the direct score", {
  cache <- tiny_directory(c("north","southx","nortxy","soutxy"),c("A","A","B","B"))
  on.exit(unlink(cache,recursive=TRUE),add=TRUE)
  x <- data.frame(a=c("north","north"),year=2001:2002)
  y <- data.frame(b=c("south","south"),source=1:2)
  for (r in c(0,1.5,3)) {
    result <- network_link(x,y,cache,MaxDist=2,MaxDist_network=2,
                           DistanceMeasure="osa",RelThresNetwork=r,ReturnDecomposition=TRUE)
    expect_equal(nrow(result$z),4L)
    expect_equal(nrow(result$z_Network),8L)
    expect_equal(result$z$stringdist,rep(2,4))
    expect_equal(result$z$stringdist2network,rep(r,4))
    expect_equal(result$z$minDist,rep(min(2,r),4))
    expect_equal(length(unique(paste(result$z$year,result$z$source))),4L)
  }
  expect_error(network_link(x,y,cache,MaxDist=2,MaxDist_network=2,RelThresNetwork=-1),
               "nonnegative")
})
test_that("F20: supplied direct embeddings can be combined with directory names", {
  cache <- tiny_directory(c("north ltd","south ltd"),c("A","A"))
  on.exit(unlink(cache,recursive=TRUE),add=TRUE)
  z <- network_link(data.frame(a="north ltd"),data.frame(b="south ltd"),cache,
                    embedx=matrix(0,1,2),embedy=matrix(3,1,2),MaxDist=0,MaxDist_network=0)
  expect_equal(nrow(z),1)
  expect_equal(z$minDist,0)
  expect_true(is.na(z$stringdist))
})

directory_vectors <- function(lines,path) {
  # Exercise the compressed cache format when the optional reader is available.
  if (requireNamespace("R.utils",quietly=TRUE)) {
    out <- gzfile(path,"wt")
    on.exit(close(out))
    writeLines(lines,out)
  } else {
    writeLines(lines,path)
  }
}

test_that("F20: precomputed ML distances use the matching directory embedding rows", {
  cache <- tiny_directory(c("north","south"),c("A","A"))
  on.exit(unlink(cache,recursive=TRUE),add=TRUE)
  path <- file.path(cache,"Directory_LinkIt_markov_Embeddings_v1.csv.gz")
  directory_vectors(c("id,d1,d2","north,0,0","south,3,3"),path)
  run <- function() network_link(data.frame(a="query"),data.frame(b="other"),cache,
                                DistanceMeasure="ml",embedx=matrix(0,1,2),embedy=matrix(3,1,2),
                                MaxDist=0,MaxDist_network=0)
  expect_equal(run()$minDist,0)
  directory_vectors(c("id,d1,d2","north,0,0"),path)
  expect_error(run(),"directory.*rows")
})

test_that("F20: require paired embeddings aligned with their input rows", {
  run <- function(right) LinkOrgs(data.frame(a="north"),data.frame(b="south"),
                                 by.x="a",by.y="b",algorithm="markov",embedx=matrix(0,1,2),
                                 embedy=right,nCores=1,ReturnProgress=FALSE)
  expect_error(run(NULL),"together")
  expect_error(run(diag(2)),"row")
})

test_that("F20: distinct embeddings survive normalization of the same directory key", {
  cache <- tiny_directory(c("North.","north","south"), c("A","A","A"))
  on.exit(unlink(cache,recursive=TRUE),add=TRUE)
  path <- file.path(cache,"Directory_LinkIt_markov_Embeddings_v1.csv.gz")
  directory_vectors(c("row,d1,d2","1,10,10","2,0,0","3,3,3"), path)
  got <- network_link(data.frame(a="query"),data.frame(b="other"),cache,
                      DistanceMeasure="ml",embedx=matrix(0,1,2),embedy=matrix(3,1,2),
                      MaxDist=0,MaxDist_network=0)
  expect_equal(got$minDist,0)
})

test_that("outer joins use the combined matches and leave both evidence tables intact", {
  cache <- tiny_directory(c("north","south"),c("A","A"))
  on.exit(unlink(cache,recursive=TRUE),add=TRUE)
  x <- data.frame(a=c("north","both","east"))
  y <- data.frame(b=c("south","both","west"))
  run <- function(join) network_link(x,y,cache,join=join,MaxDist=0,MaxDist_network=0,
                                     ReturnDiagnostics=TRUE,ReturnDecomposition=TRUE)
  inner <- run("inner")
  full <- run("full")
  expect_identical(full$z_RawNames,inner$z_RawNames)
  expect_identical(full$z_Network,inner$z_Network)
  scored <- full$z[!is.na(full$z$minDist), , drop=FALSE]
  expect_identical(scored,inner$z)
  expect_equal(nrow(full$z),4L)
  expect_identical(full$z$a[3:4],x$a[c(3L,NA_integer_)])
  expect_identical(full$z$b[3:4],y$b[c(NA_integer_,3L)])
  expect_true(all(is.na(full$z[3:4,setdiff(names(full$z),c("a","b"))])))
  truth <- data.frame(a=c("north","both"),b=c("south","both"))
  counts <- AssessMatchPerformance(x,y,scored,truth,by.x="a",by.y="b")
  expect_equal(counts[["TruePositives"]],2)
})
