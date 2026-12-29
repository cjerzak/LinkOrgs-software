# Rational interpolation, stats::quantile and the installed LinkOrgs API.
library(LinkOrgs)
stopifnot(normalizePath(find.package("LinkOrgs")) ==
          normalizePath(file.path(Sys.getenv("R_LIBS"), "LinkOrgs")))
folder <- normalizePath(commandArgs(TRUE)[1])
path <- file.path(folder, "ranks.tsv")
out <- file.path(folder, "ranks-output.tsv")
set.seed(1850)
rows <- refs <- list()
for (n in c(1:9,16L,50:52,100L,111L,999L,1000L)) {
  for (x in list(0:(n-1L),sort(sample(0:12,n,TRUE)))) {
    for (den in c(2L,3L,7L,31L)) {
      for (num in unique(c(0L,1L,den%/%2,den-1L,den))) {
        p <- num/den
        k <- length(rows) + 1L
        rows[[k]] <- paste(num,den,paste(x,collapse=","),sep="\t")
        q <- quantile(x,p,type=7,names=FALSE)
        refs[[k]] <- c(q,sum(x<=q))
      }
    }
  }
}
writeLines(unlist(rows),path)
stopifnot(system2("lake",c("env","lean","--run","bridge/Quantiles.lean",shQuote(path)),
                  stdout=out)==0L)
expected <- do.call(rbind,refs)
got <- read.table(out,sep="\t",col.names=c("num","den","accepted"))
stopifnot(nrow(got)==length(rows),all(abs(got$num/got$den-expected[,1])<1e-12),
          all(got$accepted==expected[,2]))
cat(length(rows),"type-7 thresholds and inclusive counts matched the rational evaluator\n")
# With one coordinate, nonnegative integer candidates and an origin query,
# all exact distances equal the candidates on either revision's R backend.
tested <- 0L
for (n in c(1L,2L,5L,16L,51L,100L)) for (p in c(1/400,1/3,1/2,1,1.5)) {
  y <- sample(0:9,n,TRUE)
  actual <- GetCalibratedDistThres(matrix(0,1L,1L),matrix(y,ncol=1L),
    AveMatchNumberPerAlias=p*sqrt(n),ReturnProgress=FALSE)
  ref <- max(1e-6,quantile(y,min(p,1),type=7,names=FALSE))
  stopifnot(abs(actual-ref)<1e-12)
  tested <- tested+1L
}
cat(tested,"package calibration thresholds matched the capped, floored reference\n")
