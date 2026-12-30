# Reproduce the plan's seed and draw order, independent of later calibration changes.
calibration_cases <- function() {
  set.seed(3)
  words <- strsplit(paste(
    "global first united pacific summit north delta prime urban coastal energy capital",
    "health foods media steel bank labs motors textiles systems partners holdings insurance logistics"
  ), " ")[[1]]
  names_for <- function(n)
    apply(matrix(sample(words, 3*n, TRUE), n), 1L, paste, collapse = " ")
  balanced <- list(x = names_for(400), y = names_for(400))
  # The original experiment sampled both 400-row sides twice, for A=2 and A=10.
  for (i in 1:4) sample.int(400L)
  list(balanced = balanced, unequal = list(x = names_for(100), y = names_for(900)))
}

embedding_case <- function() {
  set.seed(4)
  list(x = round(matrix(rnorm(6 * 64), 6), 7), y = round(matrix(rnorm(9 * 64), 9), 7))
}

discrete <- function(x, y, threshold = Inf, method = "jaccard", q = 2L, cores = 1L)
  LinkOrgs::pDistMatch_discrete(data.frame(a = x), data.frame(b = y), by.x = "a", by.y = "b",
      MaxDist = threshold, DistanceMeasure = method, qgram = q, nCores = cores, ReturnProgress = FALSE)

exact_distances <- function(x, y, q = 2L, method = "jaccard") {
  stringdist::stringdistmatrix(x, y, method = method, q = q, nthread = 1L)
}

# The baseline directory used different ordering of whitespace and punctuation.
directory_counts <- function() {
  d <- new.env(parent = emptyenv())
  path <- system.file("extdata", "Directory_bipartite", "directory_data_bipartite_thresh40",
                      "LinkIt_directory_bipartite.Rdata", package = "LinkOrgs", mustWork = TRUE)
  load(path, envir = d)
  d$directory <- as.data.frame(d$directory)
  names <- tolower(d$directory$alias_name)
  names <- stringr::str_replace_all(names, "\\s+", " ")
  names <- stringr::str_replace_all(names, "\\p{P}", "")
  links <- unique(data.frame(key = names, community = d$directory$canonical_id))
  links <- links[!is.na(links$key) & trimws(links$key) != "", ]
  groups <- tabulate(match(links$key, unique(links$key)))
  c(multiple = sum(groups > 1), dropped = sum(groups - 1), links = nrow(links))
}
original_route <- function() {
  cache <- tempfile("baseline-directory-")
  folder <- file.path(cache,"Directory_markov","directory_data_markov")
  dir.create(folder,recursive=TRUE)
  old <- Sys.getenv("LINKORGS_CACHE_DIR",unset=NA_character_)
  on.exit({
    if (is.na(old)) Sys.unsetenv("LINKORGS_CACHE_DIR") else Sys.setenv(LINKORGS_CACHE_DIR=old)
    unlink(cache,recursive=TRUE)
  })
  directory <- data.frame(alias_name=c("north aaa","south aaa"),canonical_id="A")
  directory_trigrams <- LinkOrgs:::trigram_index(directory$alias_name,"alias_id")
  save(directory,file=file.path(folder,"LinkIt_directory_markov.Rdata"))
  save(directory_trigrams,file=file.path(folder,"LinkIt_directory_markov_trigrams.Rdata"))
  Sys.setenv(LINKORGS_CACHE_DIR=cache)
  LinkOrgs::LinkOrgs(data.frame(a="north aab"),data.frame(b="south aab"),by.x="a",by.y="b",
          algorithm="markov",DistanceMeasure="jaccard",nCores=1,ReturnProgress=FALSE,
          MaxDist=0,MaxDist_network=.4,AveMatchNumberPerAlias=NULL,AveMatchNumberPerAlias_network=NULL)
}

directional_case <- function() {
  # A directional cost, with two candidates closer than the third for every query.
  penalty <- function(a,b) ifelse(b[1,] >= a[1,1], 10, 1)
  LinkOrgs::pFuzzyMatch_euclidean(x=data.frame(i=c("x","y","z")),y=data.frame(j=c("a","b","c")),
      embedx=matrix(c(2,3,3),ncol=1),embedy=matrix(c(0,1,4),ncol=1),
      embedDistMetric=penalty,AveMatchNumberPerAlias=1.5,ReturnProgress=FALSE)
}

option_case <- function() {
  old <- options(timeout=27L,LinkOrgs.quiet=NULL)
  on.exit(options(old))
  tbl <- data.frame(org="north")
  invisible(LinkOrgs::LinkOrgs(tbl,tbl,by="org",algorithm="fuzzy",nCores=1L,
                                AveMatchNumberPerAlias=NULL,MaxDist=0,ReturnProgress=FALSE))
  c(getOption("timeout"),is.null(getOption("LinkOrgs.quiet")))
}

# Join fixtures compare integer identities and the original values of the
# two keys. Sorting only makes the test independent of the result's row order.
join_fixture <- function(raw, network, merged, x, y, lhs, rhs) {
  m <- nrow(x)
  n <- nrow(y)
  encode <- function(v) if (!length(v)) "-" else paste(v,collapse=",")
  ids <- function(tbl) if (is.null(tbl)) integer() else tbl$rowx + (tbl$rowy-1L)*m
  dictionary <- unique(c(x[[lhs]],y[[rhs]]))
  code <- function(v) match(v,dictionary)
  input <- paste("J",m,n,encode(ids(raw)),encode(ids(network)),encode(code(x[[lhs]])),
                 encode(code(y[[rhs]])),sep="\t")
  indices <- ids(merged)
  right <- if (lhs==rhs) paste0(rhs,".y") else rhs
  values <- cbind(indices,code(merged[[lhs]]),code(merged[[right]]))
  stopifnot(!anyDuplicated(indices),setequal(indices,c(ids(raw),ids(network))),
            identical(merged[[lhs]],x[[lhs]][merged$rowx]),
            identical(merged[[right]],y[[rhs]][merged$rowy]))
  list(input=input, answer=encode(as.vector(t(values[order(indices),,drop=FALSE]))))
}
