#' Compute Discrete String Distances (Internal)
#'
#' Computes pairwise string distances between organization names in two data frames
#' using discrete distance measures (e.g., Jaccard, OSA, Jaro-Winkler). Uses q-gram
#' indexing for efficient candidate filtering and parallel processing for speed.
#'
#' @param x,y Data frames containing organization names to be matched.
#' @param by Character string; column name for matching when both data frames use the
#'   same column name. Overridden by `by.x` and `by.y` if specified.
#' @param by.x Character string; column name in `x` containing organization names.
#' @param by.y Character string; column name in `y` containing organization names.
#' @param embedDistMetric Not used in discrete matching (included for API consistency).
#' @param return_stringdist Logical; if `TRUE`, returns string distances. Default is `TRUE`.
#' @param onlyUFT Logical; if `TRUE`, processes only UTF-8 strings. Default is `TRUE`.
#' @param qgram Integer; the q-gram size for string distance calculation. Default is `2`.
#' @param DistanceMeasure Character; algorithm for computing pairwise string distances.
#'   Options include `"jaccard"`, `"osa"`, `"jw"`. See `?stringdist::stringdist` for
#'   all options. Default is `"jaccard"`.
#' @param MaxDist Numeric; maximum allowed distance between matched strings. Pairs with
#'   distances greater than this threshold are excluded. Default is `0.20`.
#' @param ReturnProgress Logical; if `TRUE`, progress information is available (currently
#'   disabled). Default is `TRUE`.
#' @param nCores Positive integer upper bound on workers. Small inputs use fewer workers. Default is `NULL`
#'   (uses single core).
#' @param ReturnMaxDistThreshold Logical; if `TRUE`, returns the distance threshold used.
#'   Default is `FALSE`.
#'
#' @return A data frame with three columns:
#' \describe{
#'   \item{ix}{Integer; row index in `x` of the matched record.}
#'   \item{iy}{Integer; row index in `y` of the matched record.}
#'   \item{stringdist}{Numeric; the string distance between the matched pair.}
#' }
#' Returns an empty data frame if no matches are found below `MaxDist`.
#'
#' @details For Jaccard thresholds below one, use an index of shared
#'   character windows of length `qgram`. At thresholds up to one half,
#'   any match must share at least half of the distinct query windows.
#'   Short names are compared directly.
#'   Two empty sets of windows have distance zero. For other metrics or a
#'   threshold of one or greater, compare every pair. Missing names are excluded.
#'   `MaxDist = Inf` or `NULL` returns all pairs with a defined distance.
#'
#' The function automatically swaps `x` and `y` if `y` has fewer rows than `x`
#' for more efficient parallelization.
#'
#' @examples
#' # Create synthetic data
#' x_orgnames <- c("apple", "oracle", "enron inc.", "mcdonalds corporation")
#' y_orgnames <- c("apple corp", "oracle inc", "enron", "mcdonalds co")
#' x <- data.frame("orgnames_x" = x_orgnames)
#' y <- data.frame("orgnames_y" = y_orgnames)
#'
#' # Compute distances
#' distances <- pDistMatch_discrete(x = x,
#'                                  y = y,
#'                                  by.x = "orgnames_x",
#'                                  by.y = "orgnames_y",
#'                                  MaxDist = 0.5)
#'
#' @seealso [pFuzzyMatch_discrete()] for the higher-level wrapper that returns
#'   merged data, [stringdist::stringdist()] for available distance measures.
#' @import stringdist
#' @importFrom plyr rbind.fill
#' @import data.table
#' @importFrom foreach foreach %dopar%
#' @export
#' @md

pDistMatch_discrete <- function(x, y, by = NULL, by.x = NULL, by.y = NULL, embedDistMetric = NULL,
                           return_stringdist = T, onlyUFT = T,
                           qgram =2, DistanceMeasure = "jaccard", MaxDist = 0.20,
                           ReturnProgress=T, nCores = NULL,
                           ReturnMaxDistThreshold = F){
  if (is.null(by.x)) by.x <- by
  if (is.null(by.y)) by.y <- by
  empty <- data.frame(ix=integer(), iy=integer(), stringdist=numeric())
  if (!nrow(x) || !nrow(y)) return(empty)
  if (is.null(by.x) || is.null(by.y) || !by.x %in% names(x) || !by.y %in% names(y))
    stop("Specify matching columns with by or by.x and by.y")
  if (is.null(MaxDist)) MaxDist <- Inf
  if (!is.numeric(MaxDist) || length(MaxDist) != 1L || is.na(MaxDist))
    stop("MaxDist must be a single numeric threshold")
  if (is.null(nCores)) nCores <- 1L
  if (!is.numeric(nCores) || length(nCores) != 1L || !is.finite(nCores) ||
      nCores < 1 || nCores != floor(nCores))
    stop("nCores must be a positive whole number")

  a <- as.character(x[[by.x]])
  b <- as.character(y[[by.y]])
  swapped <- length(b) < length(a)
  if (swapped) {
    tmp <- a
    a <- b
    b <- tmp
  }
  method <- tolower(DistanceMeasure)
  index <- NULL
  if (method == "jaccard") {
    validate_q(qgram)
    # Disjoint, nonempty q-gram sets have distance one. Only in this
    # branch is it sound to exclude a pair for having no common window.
    if (MaxDist < 1) index <- candidate_index(a,b,qgram)
  }

  n <- length(a)
  if (tolower(Sys.getenv("_R_CHECK_LIMIT_CORES_")) == "true") nCores <- min(nCores,2L)
  workers <- if (n <= 50L) 1L else as.integer(min(nCores, ceiling(n / 16)))
  sizes <- rep.int(n %/% workers, workers)
  extra <- seq_len(n %% workers)
  sizes[extra] <- sizes[extra] + 1L
  blocks <- split(seq_len(n), rep.int(seq_len(workers), sizes))
  if (workers == 1L) {
    parts <- lapply(blocks, match_block, a, b, index, method, qgram, MaxDist)
  } else {
    cl <- parallel::makeCluster(workers)
    on.exit(parallel::stopCluster(cl), add=TRUE)
    parts <- parallel::parLapply(cl, blocks, match_block, a, b, index, method, qgram, MaxDist)
  }
  matched <- do.call(rbind, unname(parts))
  if (is.null(matched)) return(empty)
  if (swapped) matched <- matched[,c(2L,1L,3L),drop=FALSE]
  data.frame(ix=as.integer(matched[,1L]), iy=as.integer(matched[,2L]),
             stringdist=matched[,3L], row.names=NULL)
}

validate_q <- function(q) {
  if (!is.numeric(q) || length(q)!=1L || !is.finite(q) || q < 1 ||
      q != floor(q) || q > .Machine$integer.max)
    stop("Jaccard qgram must be a positive integer")
}

# Only keep postings for grams present in a query. Names shorter than q
# remain eligible for direct comparison on either side.
candidate_index <- function(a, b, q) {
  left <- gram_index(a,q)
  right <- gram_index(b,q)
  vocab <- unique(left$gram)
  keys <- match(right$gram,vocab)
  list(tokens=split(match(left$gram,vocab), factor(left$row,levels=seq_along(a))),
       postings=split(right$row,factor(keys,levels=seq_along(vocab))),
       short=which(nchar(b) < q))
}

match_block <- function(rows, a, b, index, method, q, limit) {
  chunks <- lapply(rows, function(i) {
    if (is.na(a[i])) return(NULL)
    if (is.null(index) || nchar(a[i]) < q) {
      ids <- seq_along(b)
    } else {
      keys <- unique(index$tokens[[i]])
      hits <- unlist(index$postings[keys], use.names=FALSE)
      # Jaccard distance <= 1/2 requires at least half the query's
      # distinct windows in the intersection. Counting repeated hits
      # on the candidate side only overestimates that intersection.
      need <- if (limit <= .5) ceiling(length(keys)/2) else 1L
      counts <- tabulate(hits,nbins=length(b))
      counts[index$short] <- need
      ids <- which(counts >= need)
    }
    if (!length(ids)) return(NULL)
    d <- alias_distances(a[i], b[ids], method, q)
    hit <- which(d <= limit)
    if (length(hit)) cbind(i,ids[hit],d[hit])
  })
  do.call(rbind,chunks)
}
