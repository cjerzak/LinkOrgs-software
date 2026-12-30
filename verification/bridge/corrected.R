# Replay the consequential baseline examples with the installed candidate package.
# Each reference is independent of the package's index and row binding.
library(LinkOrgs)
source("bridge/fixtures.R")
stopifnot(normalizePath(find.package("LinkOrgs")) ==
            normalizePath(file.path(Sys.getenv("R_LIBS"), "LinkOrgs")))
data.table::setDTthreads(1L)
options(warn=2,sd_num_thread=1L)
results <- list()
outdir <- normalizePath(dirname(commandArgs(TRUE)[1]))
work <- tempdir()
ranks <- paste(c("nx","ny","p","rank","before_tie","first_tied","at_rank","next_rank",
                "last_tied","after_tie","cutoff","below","ties","hits"),collapse="\t")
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
  # Compare every decision to the exact Lean specification using just
  # the unprocessed input names. These fixtures need no normalization.
  stopifnot(all(grepl("^[a-z ]+$",c(case$x,case$y))))
  writeLines(case$x,file.path(work,"left.txt"))
  writeLines(case$y,file.path(work,"right.txt"))
  stopifnot(system2("lake",c("env","lean","--run","bridge/CalibrationCases.lean",shQuote(work)))==0L)
  exact <- data.table::fread(file.path(work,"pairs-exact.tsv"),header=FALSE,
                             col.names=c("num","den","keep"),data.table=FALSE)
  current <- readLines(file.path(work,"ranks-exact.tsv"))
  cutoff <- as.numeric(strsplit(strsplit(current,"\t")[[1]][11],"/")[[1]])
  err <- abs(exact$num/exact$den-as.vector(all))
  stopifnot(nrow(exact)==length(all),all(err<1e-12),identical(which(exact$keep==1L),sort(ids)),
            abs(cutoff[1]/cutoff[2]-threshold)<1e-12)
  cat(length(all),"exact Lean bigram scores and decisions matched, max error",max(err),"\n")
  ranks <- c(ranks,current)
  results[[length(results)+1L]] <- data.frame(nx=nrow(left),ny=nrow(right),
    target=2*sqrt(length(all)),threshold=t,below=sum(all<t),ties=sum(all==t),
    exhaustive=sum(all<=t),matched=nrow(got))
}
stopifnot(identical(vapply(results,function(z)z$matched,integer(1)),c(840L,606L)),
          identical(original_route()$minDist,1.5/8),nrow(directional_case())==6L,
          all(option_case()==c(27,1)))
writeLines(ranks,file.path(outdir,"exact-calibration.tsv"))
output <- do.call(rbind,results)
print(output)
write.table(output,commandArgs(TRUE)[1],sep="\t",quote=FALSE,row.names=FALSE)

# The 2 × 2 examples in Ties.lean have the same target of two. The last
# contains no repeated distances. Its floor alone admits two extra rows.
small <- function(a,b,cutoff,ids) {
  x <- matrix(c(0,-a),ncol=1L)
  y <- matrix(c(0,b),ncol=1L)
  threshold <- GetCalibratedDistThres(x,y,AveMatchNumberPerAlias=1,ReturnProgress=FALSE)
  matches <- pFuzzyMatch_euclidean(x=data.frame(i=1:2),y=data.frame(j=1:2),
     embedx=x,embedy=y,AveMatchNumberPerAlias=1,ReturnProgress=FALSE)
  stopifnot(threshold==cutoff,identical(sort(matches$i+2L*(matches$j-1L)),ids),
            all(abs(matches$stringdist-abs(x[matches$i]-y[matches$j]))<1e-15))
}
small(1/4,1/4,1/4,1:3)
small(1e-7,2e-7,1e-6,1:4)
cat("Both 2 by 2 cases reproduced the tied and floored counts in Ties.lean\n")
