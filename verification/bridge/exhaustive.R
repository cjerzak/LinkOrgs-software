# A separate, exhaustive set implementation for the candidate R matcher.
# No package tokenization, q-gram index, stringdist or pruning in the Jaccard oracle.
library(LinkOrgs)
source("bridge/fixtures.R")
stopifnot(normalizePath(find.package("LinkOrgs")) ==
          normalizePath(file.path(Sys.getenv("R_LIBS"),"LinkOrgs")))
data.table::setDTthreads(1L)
options(warn=2,sd_num_thread=1L)
set.seed(391)
make_names <- function(n) {
  alphabet <- c("a","a","b","c","汉","🎓","é","λ","\u0301"," ")
  vapply(sample(c(0:12,20,35,101,124),n,TRUE),function(size)
    paste(sample(alphabet,size,TRUE),collapse=""),character(1))
}
x <- c(NA_character_,"","ab","aaaa","三菱","aba","xx","Résumé","a  b","\u00e9",
       "e\u0301","abab","global","global",make_names(41))
y <- c("ab","bab",NA_character_,"aa","aabbccdd","a","c","réSUMÉ","a b",
       "汉🎓","三菱","a  b","global",make_names(57))
grams <- function(s,q) {
  if (is.na(s) || nchar(s)<q) return(character())
  i <- seq_len(nchar(s)-q+1L)
  unique(substring(s,i,i+q-1L))
}
reference <- function(x,y,q) {
  xs <- lapply(x,grams,q=q)
  ys <- lapply(y,grams,q=q)
  result <- matrix(NA_real_,nrow=length(x),ncol=length(y))
  for (i in which(!is.na(x))) for (j in which(!is.na(y))) {
    denom <- length(union(xs[[i]],ys[[j]]))
    result[i,j] <- if (denom==0L) 0 else 1 - length(intersect(xs[[i]],ys[[j]]))/denom
  }
  result
}
checked <- selected <- 0L
compare <- function(x,y,q,t,gold,method="jaccard",cores=1L) {
  got <- discrete(x,y,t,method,q,cores)
  pos <- got$ix + (got$iy-1L)*length(x)
  want <- which(gold <= t)
  if (!identical(sort(pos),want) || !isTRUE(all.equal(got$stringdist,gold[pos],tolerance=1e-13))) {
    stop("Exhaustive discrepancy at q=",q,", t=",t,", method=",method,
         ", got ",length(pos),", expected ",length(want),", first omitted ",setdiff(want,pos)[1])
  }
  checked <<- checked+length(gold)
  selected <<- selected+length(pos)
}
for (q in c(1:6,9L,103L,125L)) {
  gold <- reference(x,y,q)
  for (limit in c(0,1/4,.5-1e-12,.5,.5+1e-12,.85,1,Inf)) {
    compare(x,y,q,limit,gold)
    compare(y,x,q,limit,t(gold))
  }
  if (q==2L) compare(x,y,q,.5,gold,cores=3L)
}
for (method in c("osa","lv","jw","hamming")) {
  gold <- exact_distances(x,y,method=method)
  for (limit in c(0,.5,1,3,Inf)) {
    compare(x,y,2L,limit,gold,method)
    compare(y,x,2L,limit,t(gold),method)
  }
}
cat(checked,"pair decisions,",selected,"returned scores, both table orders matched exhaustive references\n")
