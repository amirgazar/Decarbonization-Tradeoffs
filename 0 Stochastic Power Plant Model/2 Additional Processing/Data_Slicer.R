library("httr")
library("htmltools")
library("jsonlite")
library("data.table")
library("lubridate")

# 1. We split the six New England state files into one CSV per generating unit.
stateCodes <- c("CT", "ME", "MA", "NH", "RI", "VT")

base_dir <- Sys.getenv("PHASED_STATES_HISTORICAL_DATA", unset=
  file.path(Sys.getenv("PHASED_ROOT", unset=getwd()), "4 External Data/U.S. EPA CAMPD"))

for (state in stateCodes) {

  state_dir <- file.path(base_dir, state)

  emissions_data_path <- file.path(state_dir, paste0("Hourly_Stochastic_Gen_", state, ".csv"))

  emissions_data <- fread(emissions_data_path)

  # 2. We use the combined facility and unit identifier to distinguish units at the same plant.
  facility_datasets <- split(emissions_data, emissions_data$Facility_Unit.ID)

  stochastic_dir <- file.path(state_dir, "Stochastic Data")
  if (!dir.exists(stochastic_dir)) {
    dir.create(stochastic_dir)
  }

  lapply(names(facility_datasets), function(facility_id) {
    facility_data <- facility_datasets[[facility_id]]
    output_path <- file.path(stochastic_dir, paste0(facility_id, ".csv"))
    fwrite(facility_data, output_path)
  })
  gc()
}
