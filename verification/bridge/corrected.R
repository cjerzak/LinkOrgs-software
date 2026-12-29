# Replay the consequential baseline examples with the installed candidate package.
# Each reference is independent of the package's index and row binding.
library(LinkOrgs)
source("bridge/fixtures.R")
stopifnot(normalizePath(find.package("LinkOrgs")) ==
            normalizePath(file.path(Sys.getenv("R_LIBS"), "LinkOrgs")))
data.table::setDTthreads(1L)
options(warn=2,sd_num_thread=1L)
results <- list()
for (case in calibration_cases()) {
  left <- data.frame(a=case$x, left=seq_along(case$x))
  right <- data.frame(b=case$y, right=seq_along(case$y))
  all <- exact_distances(case$x,case$y)
  p <- min(1,2/sqrt(length(all)))
  t <- max(1e-6,quantile(all,p,type=7,names=FALSE))
  threshold <- GetCalibratedDistThres(left,right,by.x="a",by.y="b",mode="discrete",
                 AveMatchNumberPerAlias=2,ReturnProgress=FALSE)
  got <- LinkOrgs(left,right,by.x="a",by.y="b",algorithm="fuzzy",
                  AveMatchNumberPerAlias=2,nCores=1L,ReturnProgress=FALSE)
  ids <- got$left + nrow(left)*(got$right-1L)
  stopifnot(abs(threshold-t)<1e-12,identical(sort(ids),which(all<=t)),
            all(abs(all[ids]-got$minDist)<1e-12),
            identical(got$a,left$a[got$left]),identical(got$b,right$b[got$right]))
  results[[length(results)+1L]] <- data.frame(nx=nrow(left),ny=nrow(right),
    target=2*sqrt(length(all)),threshold=t,below=sum(all<t),ties=sum(all==t),
    exhaustive=sum(all<=t),matched=nrow(got))
}
stopifnot(identical(vapply(results,function(z)z$matched,integer(1)),c(840L,606L)),
          identical(original_route()$minDist,1.5/8),nrow(directional_case())==6L,
          all(option_case()==c(27,1)))
output <- do.call(rbind,results)
print(output)
write.table(output,commandArgs(TRUE)[1],sep="\t",quote=FALSE,row.names=FALSE)
