# 1. We check the R packages before reading the large model inputs.
packages <- c("data.table", "lubridate", "zoo")
if ("costs" %in% commandArgs(TRUE)) {
  local_lib <- ".venv/lib/R-cost"
  if (dir.exists(local_lib)) .libPaths(c(local_lib,.libPaths()))
  packages <- c(packages,"dplyr","tidyr","readxl","ggplot2","scales","stringr",
                "purrr","digest","openssl","jsonlite")
}
missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if (length(missing)) stop("Install the missing packages in R with install.packages(c(",
                          paste(sprintf('"%s"',missing),collapse=", "),"))",call.=FALSE)
