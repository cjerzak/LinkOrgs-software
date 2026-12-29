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
