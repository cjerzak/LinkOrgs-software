# Record the corrected public return values as raw IEEE words. Run the
# smoke tests in the same process to verify the backend and x64 scope.
source("bridge/embedding.R")
dest <- normalizePath(commandArgs(TRUE)[1])
case <- list(x=rbind(c(0,0),c(1,-1),c(.1,-.3)),
             y=rbind(c(0,0),c(1,1),c(3,4),c(1,0),c(300,300)))
cpu <- run(case,FALSE)
jit <- run(case,TRUE)
stopifnot(!isTRUE(jax$config$jax_disable_jit),jax$default_backend()=="cpu",
          identical(cpu[,1:2],jit[,1:2]),nrow(cpu)==15L,
          all(is.finite(cpu$stringdist)),all(is.finite(jit$stringdist)),
          identical(original,jax$config$jax_enable_x64))
words <- function(values)
  vapply(values, function(v) {
    bytes <- writeBin(as.double(v),raw(),size=8L,endian="big")
    paste0("0x",paste(sprintf("%02x",as.integer(bytes)),collapse=""))
  },character(1))
obs <- data.frame(i=cpu$ix,j=cpu$iy,x1=words(case$x[cpu$ix,1]),x2=words(case$x[cpu$ix,2]),
        y1=words(case$y[cpu$iy,1]),y2=words(case$y[cpu$iy,2]),
        R=words(cpu$stringdist),JAX=words(jit$stringdist))
write.table(obs,file.path(dest,"binary64.tsv"),sep="\t",quote=FALSE,row.names=FALSE)
lines <- c("module","public import LinkOrgsV.Binary64","",
           "-- Generated from the returned doubles by bridge/observe64.R.",
           "-- PFuzzyEuclideanInternal.R 100–122 at ef232a6. See evidence/fixes.sha256",
           "-- and evidence/binary64.tsv. The reported bound is absolute.",
           "@[expose] public section","namespace LinkOrgsV.Binary64","")
for (backend in c("R","JAX")) for (i in seq_len(nrow(obs))) {
  input <- paste(unlist(obs[i,3:6]),collapse=" ")
  lines <- c(lines,sprintf("theorem observed_%s_%02d :",backend,i),
              sprintf("    certify %s %s (1/1000000000000) = true := by",input,obs[[backend]][i]),
              "  decide +kernel","")
}
writeLines(c(lines,"end LinkOrgsV.Binary64"),file.path(dest,"Samples64.lean"))
cat("Recorded",2*nrow(obs),"binary64 outputs,",sum(obs$R==obs$JAX),"bit-identical pairs\n")
