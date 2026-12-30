# Full table comparison at fixed thresholds. R supplies the raw data and
# Unicode operations. Lean independently computes preprocessing, all three
# searches, alias selection, path scores, input pairs and both original keys.
library(LinkOrgs)
stopifnot(normalizePath(find.package("LinkOrgs")) ==
          normalizePath(file.path(Sys.getenv("R_LIBS"),"LinkOrgs")))
data.table::setDTthreads(1L)
options(warn=2,sd_num_thread=1L)
work <- normalizePath(commandArgs(TRUE)[1])
encode <- function(x) if (length(x)) paste(x,collapse=",") else "-"
key <- function(x) if (is.na(x)) "?" else encode(utf8ToInt(x))
pack <- function(x) paste(vapply(x,key,character(1),USE.NAMES=FALSE),collapse=";")
generate <- function() {
  cache <- tempfile("table-directory-")
  folder <- file.path(cache,"Directory_markov","directory_data_markov")
  dir.create(folder,recursive=TRUE)
  old <- Sys.getenv("LINKORGS_CACHE_DIR",unset=NA_character_)
  on.exit({
    if (is.na(old)) Sys.unsetenv("LINKORGS_CACHE_DIR") else Sys.setenv(LINKORGS_CACHE_DIR=old)
    unlink(cache,recursive=TRUE)
  })
  Sys.setenv(LINKORGS_CACHE_DIR=cache)
  set.seed(338)
  vocabulary <- c("A.","B","NE Á","a","a  ","aba","bab","a,ba","AbABa","",
    "  .  ","Johnson & Johnson","JOHNSON JOHNSON","north aab","south aab",
    "北 京","北\t京","École","ÉCOLE、","ΔΕΗ","a\u3000b","\n &\t",NA_character_)
  inputs <- character()
  refs <- cases <- list()
  cuts <- c(-1,0,.5,1)
  for (q in 1:3) for (t in cuts) for (u in cuts) {
    directory <- data.frame(alias_name=c("a.","a","b","B","north aaa","south aaa",
                     NA_character_,"  . ","no id",sample(vocabulary,4L,TRUE)),
                     canonical_id=c(1L,2L,2L,2L,3L,3L,2L,1L,NA_integer_,sample(1:4,4L,TRUE)))
    directory_trigrams <- LinkOrgs:::trigram_index(directory$alias_name,"alias_id")
    save(directory,file=file.path(folder,"LinkIt_directory_markov.Rdata"))
    save(directory_trigrams,file=file.path(folder,"LinkIt_directory_markov_trigrams.Rdata"))
    lhs <- c("A.","A.","north aab","Johnson & Johnson",NA_character_,sample(vocabulary,1))
    rhs <- c("B","south aab","JOHNSON JOHNSON","",sample(vocabulary,3L,TRUE))
    r <- c(0,1.5,3)[1+(q+match(t,cuts)+match(u,cuts))%%3]
    alphabet <- unique(utf8ToInt(paste(na.omit(c(lhs,rhs,directory$alias_name)),collapse="")))
    lower <- utf8ToInt(tolower(intToUtf8(alphabet)))
    stopifnot(length(lower)==length(alphabet))
    chars <- intToUtf8(lower,multiple=TRUE)
    punct <- unique(lower[stringi::stri_detect_regex(chars,"\\p{P}")])
    white <- unique(lower[stringi::stri_detect_regex(chars,"\\s")])
    edges <- paste(vapply(directory$alias_name,key,character(1),USE.NAMES=FALSE),
                   ifelse(is.na(directory$canonical_id),"?",directory$canonical_id),sep=":")
    for (swapped in c(FALSE,TRUE)) {
      x <- data.frame(org=if (swapped) rhs else lhs)
      y <- data.frame(org=if (swapped) lhs else rhs)
      x$ix <- seq_len(nrow(x))
      y$iy <- seq_len(nrow(y))
      id <- length(inputs)+1L
      inputs[id] <- paste(id,q,4*t,4*u,2*r,encode(alphabet),encode(lower),encode(punct),
          encode(white),pack(x$org),pack(y$org),paste(edges,collapse=";"),sep="\t")
      z <- LinkOrgs(x,y,by="org",algorithm="markov",DistanceMeasure="jaccard",qgram=q,
          MaxDist=t,MaxDist_network=u,RelThresNetwork=r,nCores=1L,ReturnProgress=FALSE)
      stopifnot(!anyDuplicated(z[c("ix","iy")]),identical(z$org,x$org[z$ix]),
                identical(z$org.y,y$org[z$iy]),all(is.finite(z$minDist)))
      z <- z[order(z$ix,z$iy),]
      refs[[id]] <- z
      cases[[id]] <- data.frame(id=id,q=q,direct=t,network=u,weight=r,swapped=swapped,
          pairs=nrow(x)*nrow(y),returned=nrow(z))
    }
  }
  writeLines(inputs,file.path(work,"tables.tsv"))
  list(refs=refs,cases=do.call(rbind,cases))
}
expected <- generate()
path <- file.path(work,"table-results.tsv")
stopifnot(system2("lake",c("env","lean","--run","bridge/Table.lean",shQuote(file.path(work,"tables.tsv"))),
                  stdout=path)==0L)
lines <- readLines(path)
cursor <- 1L
worst <- 0
for (id in seq_along(expected$refs)) {
  z <- expected$refs[[id]]
  if (expected$cases$swapped[id]) {
    unflipped <- expected$refs[[id-1L]]
    flipped <- z[order(z$iy,z$ix),]
    stopifnot(identical(unflipped$ix,flipped$iy),identical(unflipped$iy,flipped$ix),
              all(abs(unflipped$minDist-flipped$minDist)<1e-12))
  }
  stopifnot(identical(lines[cursor],paste(id,nrow(z),sep="\t")))
  if (nrow(z)) {
    got <- read.table(text=lines[cursor+seq_len(nrow(z))],sep="\t",colClasses="character",
                      col.names=c("id","ix","iy","a","b","num","den"))
    got <- got[order(as.integer(got$ix),as.integer(got$iy)),]
    err <- abs(as.numeric(got$num)/as.numeric(got$den)-z$minDist)
    worst <- max(worst,err)
    stopifnot(all(got$id==id),all(as.integer(got$ix)==z$ix),all(as.integer(got$iy)==z$iy),
              identical(got$a,vapply(z$org,key,character(1),USE.NAMES=FALSE)),
              identical(got$b,vapply(z$org.y,key,character(1),USE.NAMES=FALSE)),
              all(err<1e-12))
  }
  cursor <- cursor+1L+nrow(z)
}
cases <- expected$cases
stopifnot(cursor==length(lines)+1L,nrow(cases)==96L,any(cases$returned==0L),
          all(cases$returned[!cases$swapped]==cases$returned[cases$swapped]))
write.table(cases,file.path(work,"table-cases.tsv"),sep="\t",quote=FALSE,row.names=FALSE)
cat(nrow(cases),"raw table pairs,",sum(cases$pairs),"row pairs,",sum(cases$returned),
    "returned rows with both original names, max score error",worst,"\n")
