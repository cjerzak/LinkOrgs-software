# Additional candidate cases for differential.R. Input encoding uses "-" for
# an empty list. Network fixtures were generated independently by network.R.
enc <- function(ns) if (length(ns)) collapse(ns) else "-"
add(paste0("D\t",readLines(file.path(folder,"directory-links.tsv"))),
    readLines(file.path(folder,"network-answers.tsv")))
add(paste0("N\t",readLines(file.path(folder,"network.tsv"))),
    readLines(file.path(folder,"network-answers.tsv")))

# Read actual worker assignment from a copy of the installed function.
# Return after block construction and before potentially launching workers.
capture_blocks <- pDistMatch_discrete
expressions <- as.list(body(capture_blocks))
idx <- which(vapply(expressions,function(e)
  is.call(e) && identical(e[[1L]],as.name("<-")) && identical(e[[2L]],as.name("blocks")),
  logical(1)))
stopifnot(length(idx)==1L)
body(capture_blocks) <- as.call(c(expressions[1:idx],list(quote(return(blocks)))))
old <- Sys.getenv("_R_CHECK_LIMIT_CORES_",unset=NA_character_)
for (n in c(1,2,16,49:53,55,60,64,65,101,1024)) {
  tbl <- data.frame(org=as.character(seq_len(n)))
  for (request in c(1,2,4,62,n+1)) for (cap in 0:1) {
    Sys.setenv("_R_CHECK_LIMIT_CORES_"=if (cap) "true" else "false")
    blocks <- capture_blocks(tbl,tbl,by="org",nCores=request,MaxDist=Inf,ReturnProgress=FALSE)
    stopifnot(identical(unlist(blocks,use.names=FALSE),seq_len(n)))
    add(paste("B",n,request,cap,sep="\t"),
        paste(vapply(blocks,enc,character(1)),collapse=";"))
  }
}
if (is.na(old)) Sys.unsetenv("_R_CHECK_LIMIT_CORES_") else Sys.setenv("_R_CHECK_LIMIT_CORES_"=old)

# A finite key universe, including errors and empty lists, duplicates and singletons.
for (k in 1:150) {
  p <- sample.int(12,sample(0:9,1),TRUE)
  t <- sample.int(12,sample(0:9,1),TRUE)
  if (k%%5==0) p <- integer()
  if (k%%7==0) t <- c(3,3,3)
  if (k%%11==0) p <- c(p,13)
  if (k%%13==0) t <- c(t,13)
  pairs <- rbind(universe,data.frame(a="outside",b="A"))
  answer <- tryCatch(enc(AssessMatchPerformance(x,y,pairs[p,],pairs[t,],by.x="a",by.y="b")),
                     error=function(e) {
                       stopifnot(grepl("outside the input pair universe",conditionMessage(e)))
                       "invalid"
                     })
  add(paste("C",12,enc(p),enc(t),sep="\t"),answer)
}

# Character classes and case mappings come from R/ICU. The order of
# transformations, deletion and whitespace runs are computed in Lean.
library(stringi)
alphabet <- c("a","Z"," ",",",".","!","—","?","&","\t","\n","\u00a0","\u3000",
              "λ","Ω","东","é","ú","Ж","🎓")
strings <- c("Johnson & Johnson","  .  ","A.\tB","", "école、大学", "ООО  —  科技",
  vapply(sample(0:32,300L,TRUE),function(n) paste(sample(alphabet,n,TRUE),collapse=""),""))
output <- LinkOrgs:::preprocess_aliases(strings,TRUE,TRUE,TRUE)
stopifnot(identical(output,LinkOrgs:::preprocess_aliases(output,TRUE,TRUE,TRUE)),
          !any(grepl("  ",output,fixed=TRUE)))
for (i in seq_along(strings)) {
  s <- strings[i]
  raw <- utf8ToInt(s)
  low <- utf8ToInt(tolower(s))
  stopifnot(length(low)==length(raw))
  chars <- intToUtf8(low,multiple=TRUE)
  punct <- unique(low[stri_detect_regex(chars,"\\p{P}")])
  space <- unique(low[stri_detect_regex(chars,"\\s")])
  add(paste("T",enc(raw),enc(low),enc(punct),enc(space),sep="\t"),enc(utf8ToInt(output[i])))
}
# Per-sample pair enumeration with omitted missing scores and repeated entries.
for (k in 1:50) {
  left <- sample(0:5,sample(0:8,1),TRUE)
  right <- sample(0:5,sample(0:8,1),TRUE)
  grid <- expand.grid(y=right,x=left)
  gold <- with(grid,(x+y)[x>0 & y>0])
  add(paste("S",enc(left),enc(right),sep="\t"),enc(gold))
}

add(readLines(file.path(folder,"joins.tsv")),readLines(file.path(folder,"join-answers.tsv")))
vocab <- c("abc","abc.","ab","ab","BA","abc","  cc","AAA","甲公司"," & ","",NA_character_)
for (k in 1:75) {
  m <- sample(1:10,1)
  n <- sample(1:11,1)
  left <- data.frame(org=sample(vocab,m,TRUE),rowx=seq_len(m))
  right <- data.frame(org=sample(vocab,n,TRUE),rowy=seq_len(n))
  out <- LinkOrgs(left,right,by="org",algorithm="fuzzy",MaxDist=sample(c(0,.3,.5,1),1),
                  nCores=1L,ReturnProgress=FALSE,ReturnDecomposition=TRUE)
  fixture <- join_fixture(out$z_RawNames,NULL,out$z,left,right,"org","org")
  add(fixture$input,fixture$answer)
}
