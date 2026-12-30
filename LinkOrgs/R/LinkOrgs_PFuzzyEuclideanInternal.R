#' Compute Normalized Euclidean Distances Between Embeddings
#'
#' Computes pairwise Euclidean distances between embedding vectors from two sets of
#' observations. This function is used internally for ML-based matching where
#' organization names have been converted to numeric embeddings.
#'
#' @param embedx Numeric matrix; embeddings for the first set of observations. Rows
#'   correspond to observations and columns to embedding dimensions.
#' @param embedy Numeric matrix; embeddings for the second set of observations. Rows
#'   correspond to observations and columns to embedding dimensions.
#' @param MaxDist Numeric; maximum allowed normalized Euclidean distance. Pairs with distances
#'   greater than this threshold are excluded. If `NULL`, all pairs are returned.
#' @param embedDistMetric Optional function; custom distance metric. If `NULL`,
#'   Euclidean distance divided by the square root of the dimension is computed. The function should take two arguments:
#'   one embedding as a column-shaped object and the transposed candidate
#'   embedding matrix. It must return one numeric distance per candidate.
#' @param ReturnProgress Logical; if `TRUE`, progress information is available
#'   (currently disabled). Default is `TRUE`.
#'
#' @return A data frame with three columns:
#' \describe{
#'   \item{ix}{Integer; row index in `embedx` of the matched record.}
#'   \item{iy}{Integer; row index in `embedy` of the matched record.}
#'   \item{stringdist}{Numeric; the normalized Euclidean distance between the matched pair's
#'     embeddings (named `stringdist` for consistency with discrete matching).}
#' }
#' Returns an empty data frame if no matches are found below `MaxDist`.
#'
#' @details This function computes Euclidean distances between all pairs of
#' embedding vectors. For efficiency:
#'
#' - Automatically swaps `embedx` and `embedy` if `embedy` has fewer rows for
#'   better vectorization.
#' - Uses R by default. Set `options(LinkOrgs.use_jax = TRUE)` to opt in to
#'   JAX on a backend supporting 64-bit arithmetic. Loading Python modules
#'   in the session does not change the selected backend.
#' - Preserves the input coordinates without rounding one table to the other.
#'
#' The function is typically called by [pFuzzyMatch_euclidean()] rather than
#' directly by users.
#'
#' @examples
#' \dontrun{
#' # Create synthetic embeddings
#' embedx <- matrix(rnorm(4 * 256), nrow = 4)
#' embedy <- matrix(rnorm(4 * 256), nrow = 4)
#'
#' # Compute distances
#' distances <- pDistMatch_euclidean(embedx = embedx,
#'                                   embedy = embedy,
#'                                   MaxDist = 5.0)
#' }
#'
#' @seealso [pFuzzyMatch_euclidean()] for the higher-level wrapper that returns
#'   merged data, [pDistMatch_discrete()] for string-distance-based matching.
#' @importFrom plyr rbind.fill
#' @import doParallel
#' @import data.table
#' @export
#' @md
pDistMatch_euclidean <- function(embedx, embedy, MaxDist = NULL, embedDistMetric=NULL, ReturnProgress = T){
  embedx <- as.matrix(embedx)
  embedy <- as.matrix(embedy)
  if (!nrow(embedx) || !nrow(embedy)) {
    return(data.frame(ix=integer(),iy=integer(),stringdist=numeric()))
  }
  if (is.null(embedDistMetric) && (ncol(embedx) == 0L || ncol(embedx) != ncol(embedy)))
    stop("Embeddings must have the same positive dimension")
  if (!is.numeric(embedx) || !is.numeric(embedy)) stop("Embeddings must be numeric")

  if (is.null(embedDistMetric)) {
    storage.mode(embedx) <- "double"
    storage.mode(embedy) <- "double"
  }

  # Only a symmetric default distance permits swapping argument order.
  swapped <- is.null(embedDistMetric) && nrow(embedy) < nrow(embedx)
  if (swapped) {
    tmp <- embedx
    embedx <- embedy
    embedy <- tmp
  }
  candidates <- nrow(embedy)
  embedy <- t(embedy)
  use_jax <- is.null(embedDistMetric) && isTRUE(getOption("LinkOrgs.use_jax", FALSE))
  if (use_jax) {
    jax_ <- reticulate::import("jax")
    jnp_ <- reticulate::import("jax.numpy")
    np_ <- reticulate::import("numpy")
    # JAX moved this context manager out of experimental. Never change
    # the caller's precision configuration beyond this function.
    x64 <- if (reticulate::py_has_attr(jax_, "enable_x64")) {
      jax_$enable_x64()
    } else {
      reticulate::import("jax.experimental")$enable_x64()
    }
    x64$`__enter__`()
    on.exit(x64$`__exit__`(NULL, NULL, NULL), add=TRUE)
    embedy <- jnp_$array(embedy, dtype=jnp_$float64)
    ColDists_jit <- jax_$jit(function(an_x) {
      jnp_$sqrt(jnp_$mean((jnp_$expand_dims(an_x, 1L) - embedy)^2, 0L))
    })
  }

  print2("Computing embedding distances...", quiet = !isTRUE(ReturnProgress))
  parts <- lapply(seq_len(nrow(embedx)), function(ix) {
    if (!is.null(embedDistMetric)) {
      dist_vec <- embedDistMetric(matrix(embedx[ix,], ncol=1L), embedy)
    } else if (use_jax) {
      query <- array(embedx[ix,], dim=ncol(embedx))
      dist_vec <- np_$array(ColDists_jit(jnp_$array(query, dtype=jnp_$float64)))
    } else {
      dist_vec <- sqrt(colMeans((embedx[ix,] - embedy)^2))
    }
    dist_vec <- as.numeric(dist_vec)
    if (length(dist_vec) != candidates)
      stop("Embedding distance must return one value per candidate")
    iy <- if (is.null(MaxDist)) seq_along(dist_vec) else which(dist_vec <= MaxDist)
    if (length(iy)) cbind(ix, iy, dist_vec[iy])
  })
  matched <- do.call(rbind, parts)
  if (is.null(matched)) return(data.frame(ix=integer(),iy=integer(),stringdist=numeric()))
  if (swapped) matched <- matched[,c(2L,1L,3L),drop=FALSE]
  data.frame(ix=as.integer(matched[,1L]),iy=as.integer(matched[,2L]),
             stringdist=matched[,3L],row.names=NULL)
}
