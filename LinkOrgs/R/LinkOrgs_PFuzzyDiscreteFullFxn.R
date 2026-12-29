#!/usr/bin/env Rscript
#' Fuzzy Match with Discrete String Distances
#'
#' Performs fuzzy matching between two data frames using string distance measures
#' (e.g., Jaccard, OSA, Jaro-Winkler). This is a wrapper around [pDistMatch_discrete()]
#' that returns the merged data frame with matched records.
#'
#' @param x,y Data frames to be merged.
#' @param by.x Character string; column name in `x` containing organization names.
#' @param by.y Character string; column name in `y` containing organization names.
#' @param embedx,embedy Optional embedding matrices (not used in discrete matching,
#'   included for API consistency).
#' @param embedDistMetric Optional custom distance metric (not used in discrete matching).
#' @param MaxDist Numeric; maximum allowed distance between matched strings. Pairs with
#'   distances greater than this threshold are excluded. If `AveMatchNumberPerAlias` is
#'   specified, it takes priority.
#' @param qgram Integer; the q-gram size for string distance calculation. Default is `2`.
#' @param DistanceMeasure Character; algorithm for computing pairwise string distances.
#'   Options include `"jaccard"`, `"osa"`, `"jw"`. See `?stringdist::stringdist` for
#'   all options. Default is `"jaccard"`.
#' @param AveMatchNumberPerAlias Target count multiplier `A`. The approximate
#'   total is `A * sqrt(nrow(x) * nrow(y))`, using the geometric mean of the
#'   two row counts. This targets `A` per row on average only for equal sizes.
#'   Default is `NULL`, which disables calibration. See [GetCalibratedDistThres()].
#' @param nCores Integer; number of CPU cores for parallel processing. Default is `NULL`
#'   (uses single core).
#' @param ReturnProgress Logical; if `TRUE`, allows progress output from lower-level
#'   matching helpers. Default is `TRUE`.
#' @param ... Additional arguments (currently unused).
#'
#' @return A data frame containing matched records from `x` and `y`, with columns from
#'   both data frames, including one-column inputs (suffixed with `.x` and `.y` respectively) and a `stringdist`
#'   column indicating the distance between each matched pair.
#'
#' @details Candidate indexing is used only when shared q-grams are
#' required for a match. See [pDistMatch_discrete()] for details.
#'
#' @examples
#' # Create synthetic data
#' x_orgnames <- c("apple", "oracle", "enron inc.", "mcdonalds corporation")
#' y_orgnames <- c("apple corp", "oracle inc", "enron", "mcdonalds co")
#' x <- data.frame("orgnames_x" = x_orgnames)
#' y <- data.frame("orgnames_y" = y_orgnames)
#'
#' # Perform fuzzy matching
#' matched <- pFuzzyMatch_discrete(x = x,
#'                                 y = y,
#'                                 by.x = "orgnames_x",
#'                                 by.y = "orgnames_y",
#'                                 MaxDist = 0.5)
#'
#' @seealso [pDistMatch_discrete()] for the underlying distance computation,
#'   [GetCalibratedDistThres()] for automatic threshold calibration,
#'   [pFuzzyMatch_euclidean()] for embedding-based matching.
#' @export
#' @md

pFuzzyMatch_discrete <- function(
    x = NULL, by.x = NULL, embedx = NULL,
    y = NULL, by.y = NULL, embedy = NULL, embedDistMetric = NULL, 
    MaxDist = NULL,
    qgram = 2, DistanceMeasure = "jaccard",
    AveMatchNumberPerAlias = NULL,
    nCores = NULL,
    ReturnProgress = T,
    ...
){
  if(!is.null(AveMatchNumberPerAlias)){
    MaxDist <- GetCalibratedDistThres(x = x, by.x = by.x,
                                      y = y, by.y = by.y,
                                      AveMatchNumberPerAlias = AveMatchNumberPerAlias,
                                      qgram = qgram,
                                      DistanceMeasure = DistanceMeasure,
                                      nCores = nCores,
                                      ReturnProgress = ReturnProgress,
                                      mode = "discrete" )
  }
  z_indices <- pDistMatch_discrete(x, by.x = by.x,
                                   y, by.y = by.y,
                                   qgram = qgram,
                                   DistanceMeasure = DistanceMeasure,
                                   MaxDist = MaxDist, 
                                   ReturnProgress = ReturnProgress,
                                   nCores = nCores)
  # Preserve data-frame shape and the original column names for one
  # column, one match and no matches. Avoid modifying data.tables by reference.
  x <- as.data.frame(x)
  y <- as.data.frame(y)
  colnames(y) <- paste(colnames(y), '.y', sep = "")
  colnames(x) <- paste(colnames(x), '.x', sep = "")
  z <- data.frame(x[z_indices$ix, , drop = FALSE],
                  y[z_indices$iy, , drop = FALSE], check.names = FALSE, row.names = NULL)
  z$stringdist <- z_indices[,"stringdist"]
  gc(); return( DeconflictNames( z  ) )
}
