# Intercept the call to jit, keeping the real closure, inputs and output.
# The observer is scoped to this disposable Rscript process.
library(LinkOrgs)
library(reticulate)
stopifnot(normalizePath(find.package("LinkOrgs")) ==
          normalizePath(file.path(Sys.getenv("R_LIBS"),"LinkOrgs")))
real_jax <- import("jax")
np <- import("numpy")
jnp <- import("jax.numpy")
observer <- import_from_path("observe",path="bridge",convert=FALSE)
jax <- list(jit=function(f) {
  kernel <- real_jax$jit(f)
  function(an_x) {
    out <- kernel(an_x)
    observer$observe(an_x,environment(f)$embedy,out)
    out
  }
})
x <- rbind(c(0,0),c(1,-1))
y <- rbind(c(0,0),c(1,1),c(3,4),c(1,0),c(300,300))
out <- pDistMatch_euclidean(x,y,ReturnProgress=FALSE)
stopifnot(nrow(out)==10L,sum(is.infinite(out$stringdist))==2L)
invisible(observer$save(normalizePath(commandArgs(TRUE)[1])))
