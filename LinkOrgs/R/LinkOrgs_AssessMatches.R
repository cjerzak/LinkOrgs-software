#' AssessMatchPerformance
#'
#' Computes match performance metrics (true/false positive and true/false negative rates)
#' by comparing predicted matches against a ground-truth dataset.
#'
#' @param x,y Data frames that were merged to produce `z`. Used to determine the
#'   universe of possible match pairs.
#' @param z Data frame containing the predicted matches to be evaluated. Must contain
#'   columns specified by `by.x` and `by.y`. For an outer join from [LinkOrgs()],
#'   pass `z[!is.na(z$minDist), , drop = FALSE]` to exclude unmatched rows.
#' @param z_true Data frame containing the ground-truth (reference) matches. Must contain
#'   columns specified by `by.x` and `by.y`.
#' @param by Character string specifying the column name for merging when both data
#'   frames use the same column name.
#' @param by.x Character string specifying the column name in `x` used for merging.
#'   Defaults to `by` if not specified.
#' @param by.y Character string specifying the column name in `y` used for merging.
#'   Defaults to `by` if not specified.
#' @param openBrowser Logical; if `TRUE`, opens browser for debugging. Default is `FALSE`.
#'
#' @details Predictions and ground truth are each deduplicated by the two
#'   key values. Each key pair counts once even for inputs with repeated
#'   rows. With a shared key name, the column with a `.y` suffix supplies
#'   the right key when present. Otherwise, if an original column name is
#'   absent, the corresponding `.x` or `.y` column is used. Rename ambiguous
#'   keys that also collide with a score or another literal suffixed column.
#'   Missing keys and a literal `"NA"` remain distinct.
#'   A key in either prediction or truth that is absent from its corresponding
#'   input table is an error.
#'   The product of the distinct key counts is computed in double
#'   precision. All integers up to `2^53` are representable exactly.
#'
#' @return A named numeric vector with the following elements:
#' \describe{
#'   \item{TruePositives}{Number of matches in `z` that are also in `z_true`.}
#'   \item{FalsePositives}{Number of matches in `z` that are not in `z_true`.}
#'   \item{FalseNegatives}{Number of matches in `z_true` that are not in `z`.}
#'   \item{TrueNegatives}{Number of non-matches correctly identified (total pairs minus
#'     TP, FP, and FN).}
#'   \item{MatchedDatasetSize}{Number of distinct key pairs in the predicted matches `z`.}
#' }
#'
#' @examples
#' # Create synthetic data
#' x_orgnames <- c("apple", "oracle", "enron inc.", "mcdonalds corporation")
#' y_orgnames <- c("apple corp", "oracle inc", "enron", "mcdonalds co")
#' x <- data.frame("orgnames_x" = x_orgnames)
#' y <- data.frame("orgnames_y" = y_orgnames)
#' z <- data.frame("orgnames_x" = x_orgnames[1:2], "orgnames_y" = y_orgnames[1:2])
#' z_true <- data.frame("orgnames_x" = x_orgnames, "orgnames_y" = y_orgnames)
#'
#' # Obtain match performance data
#' PerformanceMatrix <- AssessMatchPerformance(x = x,
#'                                             y = y,
#'                                             z = z,
#'                                             z_true = z_true,
#'                                             by.x = "orgnames_x",
#'                                             by.y = "orgnames_y")
#' print(PerformanceMatrix)
#'
#' @export
#' @md

AssessMatchPerformance <- function(x, y, z, z_true, by, by.x = by, by.y = by, openBrowser = F){
  if (openBrowser) browser()
  keys <- function(tbl, column) {
    if (!column %in% names(tbl)) stop(sprintf("Missing match column '%s'", column))
    enc2utf8(as.character(tbl[[column]]))
  }
  xkeys <- unique(keys(x,by.x))
  ykeys <- unique(keys(y,by.y))
  totalCombs <- as.double(length(xkeys)) * length(ykeys)
  pairs <- function(tbl, name) {
    # Use separate fields. Any concatenation delimiter can occur in a name.
    left <- by.x
    right <- by.y
    if (!left %in% names(tbl) && paste0(left, ".x") %in% names(tbl))
      left <- paste0(left, ".x")
    if ((identical(by.x,by.y) || !right %in% names(tbl)) &&
        paste0(right, ".y") %in% names(tbl))
      right <- paste0(right, ".y")
    result <- unique(data.table(left_key=keys(tbl,left), right_key=keys(tbl,right)))
    if (!all(result$left_key %in% xkeys) || !all(result$right_key %in% ykeys))
      stop(sprintf("%s contains keys outside the input pair universe", name))
    result
  }
  pred <- pairs(z, "z")
  truth <- pairs(z_true, "z_true")
  both <- nrow(merge(pred,truth,by=c("left_key","right_key"),sort=FALSE))
  ResultsMatrix <- c(TruePositives=both,
                     FalsePositives=nrow(pred)-both,
                     FalseNegatives=nrow(truth)-both,
                     TrueNegatives=0,
                     MatchedDatasetSize=nrow(pred))
  ResultsMatrix["TrueNegatives"] <- totalCombs - ResultsMatrix["TruePositives"] -
    ResultsMatrix["FalsePositives"] - ResultsMatrix["FalseNegatives"]
  ResultsMatrix
}
