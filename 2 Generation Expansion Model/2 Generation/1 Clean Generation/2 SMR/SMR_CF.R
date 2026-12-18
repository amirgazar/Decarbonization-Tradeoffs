# 1. We use the StarCube assumptions for a 300 MW small modular reactor.
data <- data.frame(
  Label = "SMR300",
  Category = "SMR",
  Nameplate_Capacity_MW = 300,
  CF = 0.9,
  Ramp = 1,
  Minimum_Power_Output_MW = 60,
  Enrichment = "4.95%",
  Fuel = "UO2",
  Life_of_the_Core_Fuel = "4 years",
  Burnup_GWd_t = 50,
  Reactor_Lifetime = 60
)

file_path <- file.path(Sys.getenv("PHASED_ROOT", unset=getwd()), "2 Generation Expansion Model/2 Generation/1 Clean Generation/2 SMR/1 SMR Facility Data/SMR_Facility_Data.csv")
write.csv(data, file_path, row.names = FALSE)
