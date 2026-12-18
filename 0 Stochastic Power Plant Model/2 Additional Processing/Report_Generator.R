library("httr")
library("htmltools")
library("jsonlite")
library("data.table")
library("lubridate")
library(rmarkdown)
library(dplyr)

# 1. We prepare one report per unit in the selected state.
state <- Sys.getenv("PHASED_REPORT_STATE", unset = "NH")

root <- Sys.getenv("PHASED_ROOT", unset=getwd())
base_dir <- Sys.getenv("PHASED_STATES_HISTORICAL_DATA", unset=file.path(root, "4 External Data/U.S. EPA CAMPD"))
template_dir <- Sys.getenv("PHASED_AUTOMATION", unset=file.path(root, "0 Stochastic Power Plant Model", "2 Additional Processing"))

state_dir <- file.path(base_dir, state)

facilities_data_path <- file.path(state_dir, paste0("Facilities_Data_", state, "_Clean.csv"))
emissions_data_path <- file.path(state_dir, paste0("Hourly_Stochastic_Gen_", state, ".csv"))

emissions_data <- fread(emissions_data_path)
# 2. We use the cleaned facility CSV if supplied, or the Parquet table prepared from CAMPD.
facilities_data <- if (file.exists(facilities_data_path)) {
  fread(facilities_data_path)
} else {
  as.data.table(arrow::read_parquet(sub("[.]csv$", ".parquet", facilities_data_path)))
}

# 3. We use the latest operating status for each unit.
facilities_data <- facilities_data[ , .SD[which.max(Year)], by = "Facility_Unit.ID"]

# 4. We omit retired units from the state totals used to calculate emissions shares.
retired_ids <- facilities_data[grepl("Retired", Operating_Status), Facility_Unit.ID]

emissions_data_operating <- emissions_data[!Facility_Unit.ID %in% retired_ids]

# 5. We multiply generation by the matching pollutant rate at each percentile.
calculate_sum <- function(column_prefix) {
  result_dt <- data.table()

  for (i in 1:99) {
    column_name <- paste0(column_prefix, "_", i)
    column_gen <- paste0("Gen_", i)
    sum_value <- emissions_data_operating[
      is.finite(get(column_gen)) & is.finite(get(column_name)),
      .(sum_value = sum(get(column_gen) * get(column_name) / 1e3, na.rm = TRUE))
    ]

    result_dt[, (paste0(column_prefix, "_", i)) := sum_value$sum_value]
  }

  return(result_dt)
}

column_prefixes <- c("CO2", "NOx", "SO2")

sums_results <- data.table()

for (prefix in column_prefixes) {
  result_dt <- calculate_sum(prefix)
  sums_results <- cbind(sums_results, result_dt)
}

report_dir <- file.path(state_dir, "Reports")
if (!dir.exists(report_dir)) {
  dir.create(report_dir)
}

unique_facilities <- unique(facilities_data$Facility_Unit.ID)

for (facility in unique_facilities) {
  facility_name <- facilities_data %>%
    filter(Facility_Unit.ID == facility) %>%
    pull(Facility_Name) %>%
    unique()
  facility_name <- gsub("&", "\\\\&", facility_name)

  facility_data <- emissions_data %>%
    filter(Facility_Unit.ID == facility)

  # 6. We skip units with no hourly records or zero maximum output.
  if (nrow(facility_data) == 0 || facilities_data$max_gen_MW[facilities_data$Facility_Unit.ID == facility][1] == 0) {
    next
  }

  report_path <- file.path(report_dir, paste0("Report_", facility, ".pdf"))

  rmarkdown::render(
    input = file.path(template_dir, "facility_report_template.Rmd"),
    output_file = report_path,
    params = list(
      state = facilities_data$State[facilities_data$Facility_Unit.ID == facility][1],
      operating_status = facilities_data$Operating_Status[facilities_data$Facility_Unit.ID == facility][1],
      facility_name = facility_name,
      facility_id = facilities_data$Facility_ID[facilities_data$Facility_Unit.ID == facility][1],
      unit_id = facilities_data$Unit_ID[facilities_data$Facility_Unit.ID == facility][1],
      county = facilities_data$County[facilities_data$Facility_Unit.ID == facility][1],
      primary_fuel = facilities_data$Primary_Fuel_Type[facilities_data$Facility_Unit.ID == facility][1],
      npc = facilities_data$Associated_Generators_Capacity[facilities_data$Facility_Unit.ID == facility][1],
      min_gen = round(facilities_data$min_gen_MW[facilities_data$Facility_Unit.ID == facility][1]),
      mean_gen = round(facilities_data$mean_gen_MW[facilities_data$Facility_Unit.ID == facility][1]),
      max_gen = round(facilities_data$max_gen_MW[facilities_data$Facility_Unit.ID == facility][1]),
      retired_ids = retired_ids,
      emissions_data_facility = facility_data,
      historical_data_availability = facilities_data$Reliability_Label[facilities_data$Facility_Unit.ID == facility][1],
      emissions_sum = sums_results
    ),
    envir = new.env(parent = globalenv())
  )
  gc()
}
