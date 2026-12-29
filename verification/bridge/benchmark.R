# Single-thread timings. Report the number of results too, since the algorithms
# can do very different amounts of work. Timings are never a correctness gate.
library(LinkOrgs)
source("bridge/fixtures.R")
data.table::setDTthreads(1L)
options(sd_num_thread = 1L)
full <- function(x,y,t,method) {
  mat <- exact_distances(x,y,method=method)
  hit <- which(mat <= t,arr.ind=TRUE)
  data.frame(ix=hit[,1],iy=hit[,2],stringdist=mat[hit])
}
run <- function(x,y,t,method,fn) {
  counts <- integer(3)
  times <- vapply(seq_along(counts),function(i) {
    invisible(gc())
    elapsed <- system.time(z <- fn(x,y,t,method),gcFirst=FALSE)[["elapsed"]]
    counts[[i]] <<- nrow(z)
    elapsed
  },numeric(1))
  stopifnot(length(unique(counts)) == 1)
  c(matches=counts[1], seconds=median(times))
}
cases <- calibration_cases()
set.seed(44)
sparse <- function(n) replicate(n,paste(sample(letters,16,TRUE),collapse=""))
cases$sparse <- list(x=sparse(100),y=sparse(5000))
cases$sparse$y[1:100] <- cases$sparse$x
out <- list()
for (tag in names(cases)) {
  z <- cases[[tag]]
  for (alg in c("jaccard","osa","all")) {
    t <- switch(alg,jaccard=.44,osa=2,all=Inf)
    method <- if (alg == "all") "jaccard" else alg
    for (impl in c("package","exhaustive")) {
      measurement <- run(z$x,z$y,t,method,if (impl=="package") discrete else full)
      out[[length(out)+1]] <- data.frame(case=tag,nx=length(z$x),ny=length(z$y),method,
             threshold=t,implementation=impl,matches=unname(measurement[1]),seconds=unname(measurement[2]))
    }
  }
}
result <- do.call(rbind,out)
print(result)
write.table(result,commandArgs(TRUE)[[1]],sep="\t",quote=FALSE,row.names=FALSE)
