library(data.table)
file_path <- file.path(Sys.getenv("PHASED_ROOT", unset=getwd()), "4 External Data/NREL ATB/2024-ATBe.csv")
ATB_data <- fread(file_path)

# 1. We use the 2030 capacity factors from the Moderate ATB scenario with a 20-year recovery period.
ATB_data_1 <- ATB_data[
  technology %in% c("Hydropower", "Biopower", "Nuclear", "Commercial Battery Storage") &
  techdetail %in% c("NPD5", "Dedicated", "Nuclear - Large", "8Hr Battery Storage") &
  core_metric_variable == "2030" &
  core_metric_parameter == "CF" &
  core_metric_case == "Market" &
  scenario == "Moderate" &
  crpyears == "20"
]

output_path <- file.path(Sys.getenv("PHASED_ROOT", unset=getwd()), "2 Generation Expansion Model/2 Generation/1 Clean Generation/3 Large nuclear hydro and bio/1 Clean Baseload Facility Data/CleanBaseload_Facility_Data.csv")
write.csv(ATB_data_1, output_path)
