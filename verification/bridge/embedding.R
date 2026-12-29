# Exercise both paths on the installed, repaired package, including singleton axes.
library(LinkOrgs)
source("bridge/fixtures.R")
stopifnot(normalizePath(find.package("LinkOrgs")) ==
          normalizePath(file.path(Sys.getenv("R_LIBS"),"LinkOrgs")))
run <- function(input,jit,limit=NULL) {
  opt <- options(LinkOrgs.use_jax=jit)
  on.exit(options(opt))
  pDistMatch_euclidean(input$x,input$y,MaxDist=limit,ReturnProgress=FALSE)
}
e <- embedding_case()
before <- run(e,FALSE)
jax <- reticulate::import("jax")
jnp <- reticulate::import("jax.numpy")
np <- reticulate::import("numpy")
original <- jax$config$jax_enable_x64
stopifnot(identical(before,run(e,FALSE)))
cases <- list(e, list(x=e$y,y=e$x),
              list(x=matrix(1,1,1),y=matrix(c(1,2,301),ncol=1)),
              list(x=matrix(c(0,1,2),1),y=matrix(c(0,1,2),1)),
              list(x=matrix(0,1,2),y=rbind(c(0,0),c(3,4),c(1,1),c(300,300))))
for (case in cases) {
  cpu <- run(case,FALSE)
  jit <- run(case,TRUE)
  ref <- mapply(function(i,j) sqrt(mean((case$x[i,]-case$y[j,])^2)),cpu$ix,cpu$iy)
  stopifnot(identical(cpu[,1:2],jit[,1:2]),nrow(cpu)==nrow(case$x)*nrow(case$y),
            all(abs(jit$stringdist-ref)<1e-12),all(abs(cpu$stringdist-ref)<1e-12),
            identical(original,jax$config$jax_enable_x64))
}
a <- run(e,FALSE,1.4)
b <- run(e,TRUE,1.4)
stopifnot(identical(a[,1:2],b[,1:2]))
cat("R and JAX agree on",nrow(a),"of 54 accepted pairs at threshold 1.4\n")
