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
