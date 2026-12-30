# Always test the package installed from the selected source in our private library.
suppressPackageStartupMessages(library(LinkOrgs))
stopifnot(normalizePath(find.package("LinkOrgs")) ==
            normalizePath(file.path(Sys.getenv("R_LIBS"), "LinkOrgs")),
          Sys.getenv("NOT_CRAN") == "true")
set.seed(1129)
args <- commandArgs(trailingOnly = TRUE)
tested <- testthat::test_dir(file.path(args[[1]], "tests", "testthat"),
                             package = "LinkOrgs", reporter = "summary",
                             stop_on_failure = TRUE)
tab <- as.data.frame(tested)
counts <- c(tests = nrow(tab), colSums(tab[c("failed","skipped","error","warning","passed")]))
print(counts)
stopifnot(counts["tests"] >= 86L, all(counts[c("failed","skipped","error","warning")] == 0))
if (length(args) == 2L && args[[2]] == "baseline")
  stopifnot(counts["tests"] == 86L, counts["passed"] == 182L)
if (length(args) == 2L && args[[2]] == "fixes")
  stopifnot(counts["tests"] == 124L, counts["passed"] == 386L)
