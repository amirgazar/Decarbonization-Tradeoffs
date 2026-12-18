# 1. We use the saved costs and dispatch results to plot Figures 5 and 6.
args <- commandArgs(trailingOnly=TRUE)
pilot <- "--pilot" %in% args
paths <- args[args != "--pilot"]
stopifnot(length(paths) <= 1L)
file_arg <- grep("^--file=",commandArgs(FALSE),value=TRUE)
home <- dirname(normalizePath(gsub("~+~"," ",sub("^--file=","",file_arg),fixed=TRUE)))
root <- dirname(dirname(home))
source(file.path(home,"1 Run costs.R"))
results <- if (length(paths)) paths[1] else results_folder(root,pilot)
local_python <- file.path(root,".venv/bin/python3")
python <- Sys.getenv("PHASED_PYTHON",if (file.exists(local_python)) local_python else "python3")
stopifnot(length(Sys.glob(file.path(results,"Costs*","Run.json")))>0L)
# 2. We use the existing figure scripts and pass both the same results folder.
for (number in c(5,6)) {
  script <- Sys.glob(file.path(root,"6 Figures",paste0("Figure ",number," - *"),paste0("Figure",number,"*.py")))
  stopifnot(length(script)==1L)
  status <- system2(python,c("-B",shQuote(script),"--results",shQuote(results),if(pilot)"--pilot"))
  if (status != 0L) stop("Could not generate the figure with ",script)
}
