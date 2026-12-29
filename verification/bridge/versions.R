cat(R.version.string, R.version$platform, "\n")
packages <- c("data.table", "digest", "dplyr", "fastmatch", "foreach", "doParallel",
              "plyr", "reticulate", "stringr", "stringdist", "testthat", "jsonlite",
              "stringi", "R.utils", "parallel", "stats", "roxygen2")
for (p in packages) cat(p, as.character(packageVersion(p)), "\n")
