# Historical observations only. The snapshot is intentionally tied to the pinned package.
library(LinkOrgs)
source("bridge/fixtures.R")
data.table::setDTthreads(1L)
options(warn = 2, sd_num_thread = 1L)
stopifnot(normalizePath(find.package("LinkOrgs")) ==
            normalizePath(file.path(Sys.getenv("R_LIBS"), "LinkOrgs")))
observations <- list()
record <- function(id, example, observed, comparison) {
  cat(id, example, observed, "\n")
  observations[[length(observations) + 1L]] <<- data.frame(
    id, example, observed = as.character(observed), comparison = as.character(comparison))
}
expect_error <- function(expr, pattern) {
  msg <- tryCatch({ force(expr); NULL }, error = conditionMessage)
  if (is.null(msg) || !grepl(pattern, msg)) stop("Unexpected outcome: ", msg)
  msg
}
link <- function(x,y,...) LinkOrgs(x,y, algorithm="fuzzy", nCores=1L, ReturnProgress=FALSE, ...)
pair <- function(a,b) data.frame(a,b)
assess <- function(x,y,z,truth)
  AssessMatchPerformance(data.frame(a=x),data.frame(b=y),z,truth,by.x="a",by.y="b")
distances <- function(x,y,limit=NULL)
  pDistMatch_euclidean(x,y,MaxDist=limit,ReturnProgress=FALSE)$stringdist

x <- data.frame(a=c("apple inc","apple inc","oracle"),year=c(2001,2002,2001))
y <- data.frame(b=c("apple inc","oracle"),v=1:2)
z <- link(x,y,by.x="a",by.y="b",MaxDist=0,AveMatchNumberPerAlias=NULL)
record("F1","firm-year panel rows",nrow(z),nrow(merge(x,y,by.x="a",by.y="b")))
record("F2","aba / bab at q=2 and threshold 0",nrow(discrete("aba","bab",0)),
       sum(exact_distances("aba","bab") <= 0))
record("F2","ibm / ibn at edit distance 1",nrow(discrete("ibm","ibn",1,"osa")),
       sum(exact_distances("ibm","ibn",method="osa") <= 1))
record("F2","disjoint names at Inf",nrow(discrete(c("amazon","coca cola"),c("zzz","qqq"))),4)
for (case in calibration_cases()) {
  a <- case$x
  b <- case$y
  size <- length(a)*length(b)
  label <- if (length(a) == length(b)) "F3" else "F4"
  threshold <- GetCalibratedDistThres(data.frame(a),data.frame(b),"a","b",2,
                                     mode="discrete",ReturnProgress=FALSE)
  all <- exact_distances(a,b)
  reference <- quantile(all,2/sqrt(size),type=7)
  full <- sum(all <= reference)
  available <- discrete(a,b)$stringdist
  rank <- floor((length(available)-1)*2/sqrt(size))+1
  stopifnot(available[order(available)][rank] == threshold)
  record(label,"pairs used for calibration",length(available),size)
  record(label,"threshold rank / below / tied",
         paste(rank,sum(available<threshold),sum(available==threshold),sep=" / "),
         "accept through final tie")
  record(label,"returned pairs vs full-sample quantile",nrow(discrete(a,b,threshold)),full)
  record(label,"full-sample count vs geometric target",full,2*sqrt(size))
  record(label,"full-sample averages per x / per y",sprintf("%.3f / %.3f",full/length(a),full/length(b)),
         "2 per side only for balanced sizes before ties")
}
# Keep the R-only paths before importing JAX into the global environment.
x <- data.frame(a=c("apple inc","oracle"),fiscal.year=1:2,tax.xid=3:4,rev=c(1,2))
y$rev <- c(1,9)
z <- link(x,y,by.x="a",by.y="b",MaxDist=0,AveMatchNumberPerAlias=NULL)
record("F6","retained dotted and conflicting columns",
       sum(names(z) %in% c("fiscal.year","tax.xid","rev.x","rev.y")),4)
z <- link(data.frame(org="Apple Inc"),data.frame(org="Apple"),by="org",
          MaxDist=0.6,AveMatchNumberPerAlias=NULL)
record("F7","original right name visible",any(unlist(z) == "Apple"),TRUE)
a <- "international business machines corporation of america"
b <- "ica zz"
record("F8","equal-sized inputs short-first / long-first",
       paste(nrow(discrete(b,a)), nrow(discrete(a,b)),sep=" / "),"1 / 1")
set.seed(2)
ex <- matrix(sample(0:1,40,TRUE),4)
ey <- matrix(runif(50),5)
raw <- pDistMatch_euclidean(ex,ey,ReturnProgress=FALSE)
truth <- mapply(function(i,j) sqrt(sum((ex[i,]-ey[j,])^2)),raw$ix,raw$iy)
record("F9","maximum error in original Euclidean units",
       sprintf("%.7f",max(abs(raw$stringdist-truth))),0)
z <- link(data.frame(a="Johnson & Johnson"),data.frame(b="johnson johnson"),
          by.x="a",by.y="b",MaxDist=1,AveMatchNumberPerAlias=NULL)
record("F10","post-punctuation distance",sprintf("%.6f",z$stringdist),0)
long <- paste0(strrep("ab",60),"xyzxyz")
record("F11","trigrams for a 126-character name",nrow(LinkOrgs:::trigram_index(long,"i")),nchar(long)-2)
firms <- paste("company number",1:60)
Sys.setenv("_R_CHECK_LIMIT_CORES_"="true")
parallel_result <- withCallingHandlers(discrete(firms,firms,0,cores=4L), warning = function(w) {
  if (startsWith(conditionMessage(w), "already exporting variable(s)")) invokeRestart("muffleWarning")
})
record("F12","4 workers capped at 2",nrow(parallel_result),nrow(discrete(firms,firms,0)))
Sys.unsetenv("_R_CHECK_LIMIT_CORES_")
stats <- directory_counts()
record("F13","ambiguous names / links lost / distinct links",paste(stats,collapse=" / "),"retain every link")
ids <- as.character(seq_len(50000L))
z <- suppressWarnings(assess(ids,ids,pair("1","1"),pair("1","1")))
record("F14","50000 x 50000 true negatives",z[["TrueNegatives"]],50000^2-1)
# Abort before any cross product. The source checksum guard in verify.sh is mandatory.
record("F14","50000 x 50000 automatic core selection",
       expect_error(suppressWarnings(LinkOrgs(data.frame(a=ids),data.frame(b=ids),by.x="a",by.y="b",
                    algorithm="fuzzy",ReturnProgress=FALSE)),"missing value where TRUE/FALSE needed"),
       "valid core count")
record("F15","55 rows on 62 cores",expect_error(discrete(firms[1:55],firms[1:55],0,cores=62L),
       "breaks.*not unique"),55)
record("F16","two predictions collapse to one",expect_error(assess(c("p","q"),c("r","s"),
       pair(c("p","p"),c("r","r")),pair("p","r")),"incorrect number of dimensions"),"one true positive")
z <- assess(c("p","q"),c("r","s"),pair(character(),character()),pair(c("p","p","q"),c("r","r","s")))
record("F16","false negatives with no predictions",z[["FalseNegatives"]],2)
z <- assess("p","r",pair("p","r"),pair(c("p","u","v"),c("r","u","v")))
record("F17","true negatives for out-of-universe truth",z[["TrueNegatives"]],"invalid input")
a <- c("apple","oracle","enron inc.","mcdonalds corporation")
b <- c("apple corp","oracle inc","enron","mcdonalds co")
z <- link(data.frame(a),data.frame(b),by.x="a",by.y="b",MaxDist=0.1)
record("F18","pairs above 0.1 with implicit calibration",sum(z$stringdist > .1),0)
record("F18","maximum returned distance",max(z$stringdist),0.1)
x <- data.frame(a=c("apple","oracle"))
y <- data.frame(b=c("apple corp","oracle inc"))
z <- pFuzzyMatch_discrete(x=x,y=y,by.x="a",by.y="b",MaxDist=.6,ReturnProgress=FALSE)
record("F19","discrete wrapper names",paste(names(z),collapse=" "),"a b stringdist")
z <- pFuzzyMatch_euclidean(x=x,y=y,by.x="a",by.y="b",embedx=diag(2),embedy=diag(2),
                           MaxDist=.6,ReturnProgress=FALSE)
record("F19","embedding wrapper names",paste(names(z),collapse=" "),"a b stringdist")
record("F20","precomputed embeddings and bipartite",
       expect_error(LinkOrgs(x,y,by.x="a",by.y="b",embedx=diag(2),embedy=diag(2),
                         algorithm="bipartite",ReturnProgress=FALSE,nCores=1L),"directory.*not found"),
       "working path or explicit validation")
# The separators are valid characters in organization names.
z <- pair(c("a___b","a","d"),c("c","b___c","e"))
counts <- assess(z$a,z$b,z,z)
record("extra","true positives for colliding pair labels",counts[["TruePositives"]],3)
batched <- stringdist::stringdist(c("abc","ab"),"a",q=3,method="jaccard",nthread=1L)
single <- stringdist::stringdist("ab","a",q=3,method="jaccard",nthread=1L)
record("extra","empty q-gram sets in a batch vs alone",as.character(batched[2]),single)
record("F21","network score for two positive 1/8 legs",original_route()$minDist,1.5/8)
record("F22","pairs after calibration with a directional metric",nrow(directional_case()),6)
record("F24","timeout and absent quiet setting after matching",paste(option_case(),collapse=" / "),"27 / 1")
m <- embedding_case()
r <- distances(m$x,m$y)
jax <- reticulate::import("jax")
jnp <- reticulate::import("jax.numpy")
np <- reticulate::import("numpy")
j <- distances(m$x,m$y)
record("F5","54 pairs at threshold 1.4 before / after JAX imports",
       paste(sum(r<=1.4),sum(j<=1.4),sep=" / "),"identical counts")
record("F5","same ranking in binary16 and R",identical(order(r),order(j)),"real arithmetic only")
record("F5","JAX distance at coordinate difference 300",distances(matrix(300,1,2),matrix(0,1,2)),300)
out <- do.call(rbind,observations)
stopifnot(all(paste0("F",c(1:22,24)) %in% out$id))
out <- out[order(match(out$id,paste0("F",1:24))),]
write.table(out,commandArgs(TRUE)[[1]],quote=FALSE,sep="\t",row.names=FALSE)
