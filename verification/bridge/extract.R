# TRUSTED. Parse the installed source, extract a small allowlist of arithmetic
# expressions, and reject changes of structure. No source lines are executed
# as arbitrary text. Whole-file fingerprints also bind the manual models.
walk <- function(tree, predicate) {
  if (!is.call(tree)) return(list())
  hits <- if (predicate(tree)) list(tree) else list()
  for (i in seq_along(tree)[-1L]) hits <- c(hits, walk(tree[[i]], predicate))
  hits
}
one <- function(matches, what) {
  if (length(matches) != 1L) stop("Expected one ",what,", found ",length(matches))
  matches[[1L]]
}
assignment <- function(tree, lhs) {
  hit <- one(walk(tree, function(node)
    identical(node[[1L]],as.name("<-")) && identical(node[[2L]],lhs)), deparse1(lhs))
  hit[[3L]]
}
source_fn <- function(stem, name) {
  path <- file.path(src, "R", paste0("LinkOrgs_",stem,".R"))
  source <- parse(path,keep.source=FALSE)
  expr <- one(Filter(function(a) is.call(a) && identical(a[[1]],as.name("<-")) &&
                     identical(a[[2]],as.name(name)),as.list(source)), name)
  if (!identical(expr[[3]][[3]],body(get(name,envir=asNamespace("LinkOrgs")))))
    stop("Installed package differs from source for ", name)
  list(body=expr[[3]][[3]],path=path,sha=digest::digest(path,file=TRUE,algo="sha256"))
}
cite <- function(f, lines) {
  paste0("-- ",basename(f$path)," ",lines,"  SHA-256 ",f$sha)
}

# Exact AST leaves for the listed semantic inputs. Arithmetic is emitted
# recursively in source operand order, including explicit parentheses.
arithmetic <- function(expr, leaves) {
  convert <- function(x) {
    for (item in leaves) if (identical(x,item[[1L]])) return(item[[2L]])
    if (identical(x,0.5)) return("(1 / 2)")
    if (is.call(x)) {
      op <- as.character(x[[1L]])[1L]
      if (length(x)==2 && op=="(") return(convert(x[[2L]]))
      if (length(x)==2 && op %in% c("log","exp","sqrt"))
        return(sprintf("(Real.%s %s)",op,convert(x[[2L]])))
      if (length(x)==3 && op %in% c("*","/","+","-"))
        return(sprintf("(%s %s %s)",convert(x[[2L]]),op,convert(x[[3L]])))
    }
    stop("Unreviewed expression: ",deparse1(x))
  }
  convert(expr)
}

calibration <- function(f, repaired=FALSE) {
  leaves <- list(list(quote(nrow(x)),"nx"),list(quote(nrow(y)),"ny"),
                 list(quote(AveMatchNumberPerAlias),"A"))
  original <- c("log_NPossibleMatches","log_NObs_GeometricMean","log_AveMatchesPerObs_times_NObs",
                "ImpliedQuantile")
  target <- c("productLog","sizeLog","targetLog","p")
  result <- c(cite(f,if (repaired) "88-93" else "82-87"),"def probability (A nx ny : ℝ) : ℝ :=")
  for (i in seq_along(original)) {
    node <- as.name(original[i])
    rhs <- arithmetic(assignment(f$body,node),leaves)
    result <- c(result,sprintf("  let %s : ℝ := %s",target[i],rhs))
    leaves <- c(leaves,list(list(node,target[i])))
  }
  c(result,"  p")
}

negatives <- function(f, repaired=FALSE) {
  leaves <- list(list(quote(totalCombs),"total"),list(quote(ResultsMatrix["TruePositives"]),"tp"),
                 list(quote(ResultsMatrix["FalsePositives"]),"fp"),
                 list(quote(ResultsMatrix["FalseNegatives"]),"fn"))
  rhs <- assignment(f$body,quote(ResultsMatrix["TrueNegatives"]))
  c(cite(f,if (repaired) "94-95" else "87"),"def negatives (total tp fp fn : ℕ) : ℕ :=",paste(" ",arithmetic(rhs,leaves)))
}

network <- function(f, repaired=FALSE) {
  if (repaired) return(corrected_network(f))
  # apply(..., 1, max) operates rowwise only on the two selected columns.
  # The missing-value policy and the subsequent grouping are modeled separately.
  op <- assignment(f$body,quote(z$maxDist2Network))
  stopifnot(identical(op,quote(apply(z[,c("stringdist.y2network","stringdist.x2network")],1,max))))
  leaves <- list(list(quote(RelThresNetwork),"r"),
                 list(quote(f2n(z$stringdist.x2network)),"x"),
                 list(quote(f2n(z$stringdist.y2network)),"y"))
  x <- arithmetic(assignment(f$body,quote(z$stringdist.x2network)),leaves)
  y <- arithmetic(assignment(f$body,quote(z$stringdist.y2network)),leaves)
  c(cite(f,"727-731"),"def pathScore (r x y : ℝ) : ℝ :=",paste(" ",op[[4L]],y,x))
}

kernel_fn <- function(f) {
  node <- one(walk(f$body,function(x) identical(x[[1]],quote(jax_$jit))),"JAX kernel")
  closure <- node[[2L]]
  stopifnot(identical(closure[[1]],as.name("function")),
            identical(closure[[2]],formals(function(an_x) NULL)))
  # The only transformation exposes the closed-over candidate matrix as
  # a second argument. Keep the actual R body, including the exponent type.
  closure[[2]] <- formals(function(an_x,embedy) NULL)
  jnp_ <- reticulate::import("jax.numpy")
  eval(closure)
}
fallback <- function(f, repaired=FALSE) {
  if (repaired) {
    one(walk(f$body,function(x) identical(x,
      quote(dist_vec <- sqrt(colMeans((embedx[ix,] - embedy)^2))))),"normalized R fallback")
    return(c(cite(f,"113"),"def rDist {d : ℕ} (x y : Fin d → ℝ) : ℝ :=",
             "  Real.sqrt ((∑ i, (x i - y i) ^ 2) / d)"))
  }
  matches <- walk(f$body,function(x)
    identical(x[[1]],as.name("<-")) && identical(x[[2]],quote(dist_vec)) &&
    identical(x[[3]],quote(colSums((embedx[ix,] - embedy)^2)^0.5)))
  one(matches,"R fallback")
  c(cite(f,"142"),"def rDist {d : ℕ} (x y : Fin d → ℝ) : ℝ :=",
    "  Real.sqrt (∑ i, (x i - y i) ^ 2)")
}

# Vector primitives only have the following interpretations at the reviewed
# sites. For pmin, two absent inputs correspond to no combined output row.
corrected_network <- function(f) {
  score <- assignment(f$body,quote(paths$stringdist2network))
  stopifnot(identical(score,quote(RelThresNetwork *
            pmax(paths$stringdist.x2network,paths$stringdist.y2network))))
  minimum <- walk(f$body,function(x) identical(x[[1L]],as.name("<-")) &&
                    identical(x[[2L]],quote(z$minDist)))
  stopifnot(length(minimum)==2L,identical(minimum[[1L]][[3L]],quote(z$stringdist)),
            identical(minimum[[2L]][[3L]],quote(pmin(z$stringdist,z$stringdist2network,na.rm=TRUE))))
  # Only the exact, validated vector operators above may be scalarized.
  op <- substring(as.character(score[[3L]][[1L]]),2)
  combine <- substring(as.character(minimum[[2L]][[3L]][[1L]]),2)
  c(cite(f,"575-576"),"def pathScore (r x y : ℝ) : ℝ :=",
    sprintf("  r %s (%s x y)",as.character(score[[1L]]),op),"",
    cite(f,"551, 580-581"),
    "def choose {α : Type} [LinearOrder α] (direct via : Option α) : Option α :=",
    "  match direct, via with",
    sprintf("  | some x, some y => some (%s x y)",combine),
    "  | some x, none => some x",
    "  | none, other => other")
}

# T2. Expose the pre-quantile cap and post-quantile floor. The quantile
# operator itself is tested against an independent mathematical specification.
corrected_threshold <- function(f) {
  threshold <- assignment(f$body,quote(threshold))
  stopifnot(identical(threshold,quote(quantile(dist_values,probs=min(1,ImpliedQuantile),
                                              type=7,names=FALSE))))
  one(walk(f$body,function(x) identical(x,
      quote(IMPLIED_MATCH_DIST_THRES <- max(1e-6,abs(threshold))))),"threshold clamp")
  c(cite(f,"96-97"),"def capped (A nx ny : ℝ) : ℝ := min 1 (probability A nx ny)","",
    cite(f,"98"),"def threshold (q : ℝ) : ℝ := max (1/1000000) |q|")
}

corrected_product <- function(f) {
  expr <- assignment(f$body,quote(totalCombs))
  stopifnot(identical(expr,quote(as.double(length(xkeys))*length(ykeys))))
  c(cite(f,"71"),"def product (nx ny : ℕ) : ℕ := nx * ny")
}
