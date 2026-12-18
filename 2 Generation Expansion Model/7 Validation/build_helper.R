# 1. We compile the pinned source into the R session's temporary directory.
compile_helper <- function() {
  out <- tempfile("phased_", fileext=.Platform$dynlib.ext)
  linker <- if (Sys.info()[["sysname"]]=="Darwin") "-dynamiclib" else "-shared"
  rc <- system2("cc", c("-O3", "-std=c99", "-fPIC", linker,
                        shQuote("../5 Dispatch Curve/reconcile.c"), "-lm", "-o", shQuote(out)))
  if (rc!=0L) stop("Unable to compile reconcile.c")
  dyn.load(out)
}
