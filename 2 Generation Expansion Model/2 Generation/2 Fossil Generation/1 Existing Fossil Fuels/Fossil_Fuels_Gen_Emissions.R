library(data.table)

# 1. We pool hourly generation and emissions profiles for the six New England states.
stateCodes <- c("CT", "ME", "MA", "NH", "RI", "VT")

base_dir <- file.path(Sys.getenv("PHASED_ROOT", unset=getwd()), "4 External Data/U.S. EPA CAMPD/")
all_emissions_data <- list()

for (state in stateCodes) {
  state_dir <- file.path(base_dir, state)
  emissions_data_path <- file.path(state_dir, paste0("Hourly_Stochastic_Gen_", state, ".csv"))

  if (file.exists(emissions_data_path)) {
    emissions_data <- fread(emissions_data_path)

    all_emissions_data[[state]] <- emissions_data
  } else {
    message(paste("File not found for state:", state))
  }
}

combined_emissions_data <- rbindlist(all_emissions_data, fill = TRUE)

# 2. We retain only facility and unit IDs present in the New England fleet.
path <- file.path(Sys.getenv("PHASED_ROOT", unset=getwd()), "2 Generation Expansion Model/2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/1 Fossil Fuels Facilities Data/Fossil_Fuel_Facilities_Data.csv")
facilities_data_NE <- fread(path)

valid_facility_ids <- unique(facilities_data_NE$Facility_Unit.ID)

filtered_combined_emissions_data <- combined_emissions_data[Facility_Unit.ID %in% valid_facility_ids]

output_path <- file.path(Sys.getenv("PHASED_ROOT", unset=getwd()), "2 Generation Expansion Model/2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/2 Fossil Fuels Generation and Emissions/Fossil_Fuel_Generation_Emissions.csv")

fwrite(filtered_combined_emissions_data, file = output_path)
