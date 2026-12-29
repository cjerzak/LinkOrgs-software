# Reference D5 using direct enumeration of every alias on both sides.
# Integer edit distances and half-integer multipliers give exact scores.
library(LinkOrgs)
source("bridge/fixtures.R")
stopifnot(normalizePath(find.package("LinkOrgs")) ==
          normalizePath(file.path(Sys.getenv("R_LIBS"),"LinkOrgs")))
data.table::setDTthreads(1L)
options(warn=2,sd_num_thread=1L)
root <- normalizePath(commandArgs(TRUE)[1])
serialize_scores <- function(v) if (length(v)) paste(v,collapse=",") else "-"
run <- function() {
  cache <- tempfile("linkorgs-groups-")
  folder <- file.path(cache,"Directory_markov","directory_data_markov")
  dir.create(folder,recursive=TRUE)
  old <- Sys.getenv("LINKORGS_CACHE_DIR",unset=NA_character_)
  on.exit({
    if (is.na(old)) Sys.unsetenv("LINKORGS_CACHE_DIR") else Sys.setenv(LINKORGS_CACHE_DIR=old)
    unlink(cache,recursive=TRUE)
  })
  Sys.setenv(LINKORGS_CACHE_DIR=cache)
  set.seed(584)
  words <- c("a", "aba","abc","aac","abcc","abcde","abcx","abxde","acb","abx","cc","zyx","东北")
  community <- c("g1","g2","a_b","104","1102")
  rows <- answers <- classes <- joins <- keys <- ungrouped <- character()
  for (round in 1:48) {
    directory <- data.frame(alias_name=c("aba","aba","abc","abc","abx","acb",sample(words,10,TRUE)),
        canonical_id=c("g1","g2","g1","g1","g2","104",sample(community,10,TRUE)))
    directory_trigrams <- LinkOrgs:::trigram_index(directory$alias_name,"alias_id")
    save(directory,file=file.path(folder,"LinkIt_directory_markov.Rdata"))
    save(directory_trigrams,file=file.path(folder,"LinkIt_directory_markov_trigrams.Rdata"))
    x <- data.frame(a=c("aba","aba",sample(words,3,TRUE)),rowx=1:5)
    y <- data.frame(b=c("abc","abx","abc",sample(words,3,TRUE)),rowy=1:6)
    direct <- c(0,1,2,-1)[1+(round-1)%%4]
    leg <- c(0,1,2,-1)[1+((round-1)%/%4)%%4]
    twice <- c(0L,3L,6L)[1+(round-1)%/%16]
    out <- LinkOrgs(x,y,by.x="a",by.y="b",algorithm="markov",DistanceMeasure="osa",
                    MaxDist=direct,MaxDist_network=leg,RelThresNetwork=twice/2,
                    ReturnDecomposition=TRUE,nCores=1L,ReturnProgress=FALSE)
    raw <- exact_distances(x$a,y$b,method="osa")
    l <- exact_distances(x$a,directory$alias_name,method="osa")
    r <- exact_distances(y$b,directory$alias_name,method="osa")
    groups <- split(seq_len(nrow(directory)),directory$canonical_id)
    z <- out$z
    fixture <- join_fixture(out$z_RawNames,out$z_Network,z,x,y,"a","b")
    joins <- c(joins,fixture$input)
    keys <- c(keys,fixture$answer)
    seen <- paths <- 0L
    for (i in seq_len(nrow(x))) for (j in seq_len(nrow(y))) {
      d <- raw[i,j]
      d <- d[d<=direct]
      via <- numeric()
      links <- character()
      for (g in groups) {
        a <- l[i,g]
        b <- r[j,g]
        a <- a[a<=leg]
        b <- b[b<=leg]
        links <- c(links,paste(serialize_scores(a),serialize_scores(b),sep=":"))
        if (length(a) && length(b)) via <- c(via,(twice/2)*max(min(a),min(b)))
      }
      paths <- paths + length(via)
      all <- c(d,via)
      classes <- c(classes,if (length(d)) if (length(via)) "both" else "direct"
                 else if (length(via)) "network" else "neither")
      hit <- which(z$rowx==i & z$rowy==j)
      stopifnot(length(hit)==as.integer(length(all)>0))
      if (length(all)) {
        seen <- seen+1L
        stopifnot(z$minDist[hit]==min(all),if (length(d)) z$stringdist[hit]==d else is.na(z$stringdist[hit]),
                  if (length(via)) z$stringdist2network[hit]==min(via) else is.na(z$stringdist2network[hit]))
      }
      rows <- c(rows,paste(twice,serialize_scores(d),paste(links,collapse=";"),sep="\t"))
      # Separate end-to-end check, starting from the ungrouped directory.
      alias <- match(directory$alias_name,words)
      group <- match(directory$canonical_id,community)
      edge <- paste(alias,group,ifelse(l[i,]<=leg,l[i,],"-"),ifelse(r[j,]<=leg,r[j,],"-"),sep=":")
      ungrouped <- c(ungrouped,paste(twice,serialize_scores(d),paste(edge,collapse=";"),sep="\t"))
      answers <- c(answers,if (length(hit)) as.character(2*z$minDist[hit]) else "-")
    }
    stopifnot(nrow(z)==seen,if (is.null(out$z_Network)) paths==0 else nrow(out$z_Network)==paths)
  }
  stopifnot(length(unique(classes))==4L)
  print(table(classes))
  writeLines(ungrouped,file.path(root,"directory-links.tsv"))
  writeLines(joins,file.path(root,"joins.tsv"))
  writeLines(keys,file.path(root,"join-answers.tsv"))
  writeLines(rows,file.path(root,"network.tsv"))
  writeLines(answers,file.path(root,"network-answers.tsv"))
  cat(length(rows),"network combinations and returned row counts matched exhaustive enumeration\n")
}
run()
