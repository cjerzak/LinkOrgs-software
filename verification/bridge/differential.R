library(LinkOrgs)
source("bridge/fixtures.R")
stopifnot(normalizePath(find.package("LinkOrgs")) ==
          normalizePath(file.path(Sys.getenv("R_LIBS"),"LinkOrgs")))
data.table::setDTthreads(1L)
options(sd_num_thread=1L)
args <- commandArgs(TRUE)
folder <- normalizePath(args[1])
fixed <- length(args)>1L && args[2]=="fixed"
driver <- if (fixed) "bridge/Patched.lean" else "bridge/Differential.lean"
limits <- if (fixed) c(0,.25,.5,.75,1,2) else c(0,.5,1)
scale <- if (fixed) 4L else 2L
tests <- answers <- list()
add <- function(input, output) {
  tests[[length(tests)+1L]] <<- input
  answers[[length(answers)+1L]] <<- output
}
short <- c("", "a","b","aa","aba","bab","ab","三菱","三菱商事","résumé","ΔΕΗ", NA_character_)
long <- vapply(c(100:103,126),function(n) paste0(strrep("b",n-3),"xyz"),character(1))
other <- c("xyz","zzzzzzzz","aba","café","company","☁️",NA_character_)
sets <- list(c(short,long,short[4:6],"abcabc","aaaaa","abaxx"),other)
missing <- function(x) ifelse(is.na(x),"#NA",x)
for (order in list(1:2,2:1)) {
  a <- sets[[order[1]]]
  b <- sets[[order[2]]]
  for (q in 1:3) for (limit in limits) {
    z <- discrete(a,b,limit,q=q)
    grid <- expand.grid(i=seq_along(a),j=seq_along(b))
    # Compare each pair independently. In stringdist 0.9.17, a batched
    # comparison of two empty q-gram sets may spuriously return NaN.
    gold <- mapply(function(i,j) stringdist::stringdist(a[i],b[j],q=q,method="jaccard",nthread=1L),
                   grid$i,grid$j)
    keep <- (grid$i+(grid$j-1)*length(a)) %in% (z$ix+(z$iy-1)*length(a))
    stopifnot(sum(keep)==nrow(z), !anyNA(z$stringdist),
              all(abs(gold[z$ix+(z$iy-1)*length(a)]-z$stringdist)<1e-12))
    if (fixed) stopifnot(identical(keep,!is.na(gold) & gold<=limit))
    add(paste("M",as.integer(length(a)>length(b)),grid$i,grid$j,missing(a[grid$i]),
              missing(b[grid$j]),q,scale*limit,sep="\t"),
        data.frame(i=grid$i,j=grid$j,dist=gold,hit=as.integer(keep)))
  }
}
set.seed(115)
collapse <- function(z) paste(z,collapse=",")
x <- data.frame(a=letters[1:4])
y <- data.frame(b=LETTERS[1:3])
universe <- expand.grid(a=x$a,b=y$b,stringsAsFactors=FALSE)
for (k in 1:60) {
  p <- sample.int(12,sample.int(12,1))
  t <- sample.int(12,sample.int(12,1))
  if (length(p)>1L) p <- c(p,p[1])
  if (length(t)>1L) t <- c(t,t[1])
  z <- AssessMatchPerformance(x,y,universe[p,],universe[t,],by.x="a",by.y="b")
  add(paste("C",12,collapse(p),collapse(t),sep="\t"),collapse(if (fixed) z else z[1:4]))
}
if (fixed) {
  source("bridge/extended.R")
} else for (n in c(50L,51L,52L,60L,101L)) {
  for (k in if (n<=50L) 1L else c(1L,2L,3L,n-1L)) {
    breaks <- round(seq(.5,n,length.out=k+1L))
    idx <- cut(seq_len(n),breaks,labels=FALSE)
    rows <- unlist(lapply(seq_len(k),function(i) which(idx==i)))
    add(paste("B",k,collapse(breaks),sep="\t"),collapse(rows))
  }
}
inputs <- file.path(folder,"inputs.tsv")
outputs <- file.path(folder,"outputs.tsv")
writeLines(unlist(tests),inputs)
stopifnot(system2("lake",c("env","lean","--run",driver,shQuote(inputs)),
                  stdout=outputs)==0L)
lines <- readLines(outputs)
stopifnot(length(lines)==length(unlist(tests)))
start <- 0L
for (i in seq_along(tests)) {
  got <- lines[start+seq_along(tests[[i]])]
  start <- start+length(got)
  want <- answers[[i]]
  if (is.data.frame(want)) {
    value <- read.table(text=got,sep="\t",col.names=c("i","j","num","den","hit"))
    success <- value$i==want$i & value$j==want$j & value$hit==want$hit &
               (is.na(want$dist)==is.na(value$num)) &
               (is.na(want$dist) | abs(value$num/value$den - want$dist)<1e-12)
    if (!all(success)) stop("Mismatch for ",tests[[i]][which(!success)[1]],
                            " got ",got[which(!success)[1]])
  } else if (!identical(got,want)) stop(tests[[i]]," expected ",want," got ",got)
}
print(table(substr(unlist(tests),1,1)))
cat(length(lines),"differential checks passed\n")
