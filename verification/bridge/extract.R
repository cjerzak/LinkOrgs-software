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

calibration <- function(f) {
  leaves <- list(list(quote(nrow(x)),"nx"),list(quote(nrow(y)),"ny"),
                 list(quote(AveMatchNumberPerAlias),"A"))
  original <- c("log_NPossibleMatches","log_NObs_GeometricMean","log_AveMatchesPerObs_times_NObs",
                "ImpliedQuantile")
  target <- c("productLog","sizeLog","targetLog","p")
  result <- c(cite(f,"82-87"),"def probability (A nx ny : ℝ) : ℝ :=")
  for (i in seq_along(original)) {
    node <- as.name(original[i])
    rhs <- arithmetic(assignment(f$body,node),leaves)
    result <- c(result,sprintf("  let %s : ℝ := %s",target[i],rhs))
    leaves <- c(leaves,list(list(node,target[i])))
  }
  c(result,"  p")
}

negatives <- function(f) {
  leaves <- list(list(quote(totalCombs),"total"),list(quote(ResultsMatrix["TruePositives"]),"tp"),
                 list(quote(ResultsMatrix["FalsePositives"]),"fp"),
                 list(quote(ResultsMatrix["FalseNegatives"]),"fn"))
  rhs <- assignment(f$body,quote(ResultsMatrix["TrueNegatives"]))
  c(cite(f,"87"),"def negatives (total tp fp fn : ℕ) : ℕ :=",paste(" ",arithmetic(rhs,leaves)))
}

network <- function(f) {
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
fallback <- function(f) {
  matches <- walk(f$body,function(x)
    identical(x[[1]],as.name("<-")) && identical(x[[2]],quote(dist_vec)) &&
    identical(x[[3]],quote(colSums((embedx[ix,] - embedy)^2)^0.5)))
  one(matches,"R fallback")
  c(cite(f,"142"),"def rDist {d : ℕ} (x y : Fin d → ℝ) : ℝ :=",
    "  Real.sqrt (∑ i, (x i - y i) ^ 2)")
}
