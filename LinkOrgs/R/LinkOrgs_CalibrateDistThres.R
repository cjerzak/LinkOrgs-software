#' GetCalibratedDistThres
#'
#' Calibrates a distance threshold based on a target average number of matches per alias.
#' Samples up to 1,000 rows without replacement from each input and uses all
#' finite distances in their Cartesian product to determine the threshold
#' that would yield approximately the desired number of matches.
#'
#' @param x Input data. For `mode = "euclidean"`: an embedding matrix where rows are observations
#'   and columns are embedding dimensions. For `mode = "discrete"`: a data frame containing
#'   the column specified by `by.x`.
#' @param y Input data. For `mode = "euclidean"`: an embedding matrix where rows are observations
#'   and columns are embedding dimensions. For `mode = "discrete"`: a data frame containing
#'   the column specified by `by.y`.
#' @param by.x Column name in `x` to use for matching. Only used when `mode = "discrete"`.
#' @param by.y Column name in `y` to use for matching. Only used when `mode = "discrete"`.
#' @param AveMatchNumberPerAlias Target count multiplier `A`. The approximate
#'   total is `A * sqrt(nrow(x) * nrow(y))`, using the geometric mean of the
#'   two row counts. This targets `A` per row on average only for equal sizes.
#'   Default is `5`. The type-7 quantile probability is capped at 1.
#'   Tied values, the minimum threshold of `1e-6`, and sampling can raise or
#'   lower the number of returned pairs relative to this target.
#' @param qgram The q-gram size for string distance calculation. Only used when
#'   `mode = "discrete"`. Default is 2.
#' @param DistanceMeasure The string distance measure to use. Only used when
#'   `mode = "discrete"`. Options include "jaccard", "osa", "jw". See
#'   `?stringdist::stringdist` for all options. Default is "jaccard".
#' @param nCores Number of CPU cores for parallel computation. Only used when
#'   `mode = "discrete"`. Default is NULL (auto-detect).
#' @param embedDistMetric Optional custom distance metric for `mode = "euclidean"`.
#' @param ReturnProgress Logical; if `TRUE`, allows progress output from lower-level
#'   matching helpers. Default is `TRUE`.
#' @param mode Character string specifying the distance computation mode.
#'   Must be either "euclidean" (for embedding-based matching) or "discrete"
#'   (for string-based matching). Default is "euclidean".
#'
#' @return A numeric value representing the calibrated distance threshold.
#'
#' @importFrom stats quantile
#' @export
#' @md

GetCalibratedDistThres <- function(x = NULL, y = NULL,
                                   by.x = NULL, by.y = NULL,
                                   AveMatchNumberPerAlias = 5L,
                                   qgram = 2L, DistanceMeasure = "jaccard", nCores = NULL, 
                                   embedDistMetric = NULL,
                                   ReturnProgress = T,
                                   mode = "euclidean"){
  if(!mode %in% c("euclidean", "discrete")){
    stop("mode must be either 'euclidean' or 'discrete'")
  }
  print2("Calibrating via AveMatchNumberPerAlias...", quiet = !isTRUE(ReturnProgress))
  
  if(is.null(x) || is.null(y) || nrow(x) == 0 || nrow(y) == 0){
    print2("Calibrated accept match dist threshold: Inf", quiet = !isTRUE(ReturnProgress))
    return(Inf)
  }

  # first, calculate all pairwise distances between x and y for a random subsample
  cal_x_indices <- sample(seq_len(nrow(x)), min(nrow(x),1000), replace = F)
  cal_y_indices <- sample(seq_len(nrow(y)), min(nrow(y),1000), replace = F)

  if(mode == "euclidean"){
    DistMat <- pDistMatch_euclidean(embedx = x[cal_x_indices,, drop = FALSE],
                                    embedy = y[cal_y_indices,, drop = FALSE],
                                    embedDistMetric = embedDistMetric,
                                    ReturnProgress = ReturnProgress)
  }

  if(mode == "discrete"){
    DistanceMeasure <- tolower(DistanceMeasure)
    if (DistanceMeasure == "jaccard") validate_q(qgram)
    # Calibration needs the entire sample distribution, including pairs
    # that candidate pruning would exclude at a small matching threshold.
    a <- as.character(x[[by.x]][cal_x_indices])
    b <- as.character(y[[by.y]][cal_y_indices])
    dist_values <- unlist(lapply(a, alias_distances, y = b, method = DistanceMeasure,
                                 q = qgram), use.names = FALSE)
  } else {
    dist_values <- DistMat$stringdist
  }

  dist_values <- dist_values[is.finite(dist_values)]
  IMPLIED_MATCH_DIST_THRES <- Inf
  if(length(dist_values) > 0){
    # then,calculate the implied quantile needed to generate a specific # of matches,
    # for the full inner-joined dataset
    log_NPossibleMatches <- log(nrow(y)) + log(nrow(x))
    log_NObs_GeometricMean <-  0.5* (log(nrow(x))+log(nrow(y))) # performs: log((nx*ny)^0.5)
    log_AveMatchesPerObs_times_NObs <- log(AveMatchNumberPerAlias) + log_NObs_GeometricMean

    # log(AveMatchesPerObs*nObs / NPossibleMatches)
    ImpliedQuantile <- exp(log_AveMatchesPerObs_times_NObs - log_NPossibleMatches)

    #get implied distance thres from random sample of distances
    threshold <- quantile(dist_values, probs = min(1, ImpliedQuantile),
                          type = 7, names = FALSE)
    IMPLIED_MATCH_DIST_THRES <- max(1e-6, abs(threshold))
  }
  print2( sprintf("Calibrated accept match dist threshold: %.6f", IMPLIED_MATCH_DIST_THRES),
          quiet = !isTRUE(ReturnProgress) )

  return( IMPLIED_MATCH_DIST_THRES )
}
