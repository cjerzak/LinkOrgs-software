# Independent census of valid distinct alias-community links in the bundled
# directory. Also exercise the real loading path with precomputed embeddings.
library(LinkOrgs)
stopifnot(normalizePath(find.package("LinkOrgs")) ==
          normalizePath(file.path(Sys.getenv("R_LIBS"),"LinkOrgs")))
data.table::setDTthreads(1L)
d <- new.env(parent=emptyenv())
path <- system.file("extdata","Directory_bipartite","directory_data_bipartite_thresh40",
                    "LinkIt_directory_bipartite.Rdata",package="LinkOrgs",mustWork=TRUE)
load(path,envir=d)
raw <- d$directory[,"alias_name"]
ids <- d$directory[,"canonical_id"]
# ICU supplies character classes, as in the specification's trust statement.
keys <- stringi::stri_replace_all_regex(tolower(raw),"\\p{P}","")
keys <- stringi::stri_replace_all_regex(keys,"\\s+"," ")
valid <- !is.na(keys) & nzchar(trimws(keys)) & !is.na(ids)
links <- unique(data.frame(key=keys[valid],group=ids[valid],stringsAsFactors=FALSE))
alias <- unique(links$key)
size <- tabulate(match(links$key,alias))
# Use the most ambiguous spelling, with position as a stable tiebreaker.
pick <- alias[which.max(size)]
original <- raw[match(pick,keys)]
expected <- links$group[links$key==pick]
stopifnot(length(expected)>1)
out <- LinkOrgs(data.frame(lhs=original),data.frame(rhs=original),
                by.x="lhs",by.y="rhs",algorithm="bipartite",DistanceMeasure="osa",
                embedx=matrix(0,1,2),embedy=matrix(3,1,2),MaxDist=0,MaxDist_network=0,
                nCores=1L,ReturnDecomposition=TRUE,ReturnProgress=FALSE)
stopifnot(nrow(out$z_RawNames)==0L,nrow(out$z)==1L,is.na(out$z$stringdist),
          out$z$minDist==0,nrow(out$z_Network)==length(expected),
          setequal(out$z_Network$ID_MATCH,expected),all(out$z_Network$stringdist2network==0))
result <- data.frame(raw_rows=length(raw),valid_rows=sum(valid),links=nrow(links),
                     keys=length(alias),ambiguous=sum(size>1L),extra_links=sum(size-1L),
                     tested_communities=length(expected),tested_output_rows=nrow(out$z))
print(result)
write.table(result,commandArgs(TRUE)[1],sep="\t",quote=FALSE,row.names=FALSE)
