if (!isTRUE(getOption("phased.cost_runner", FALSE))) stop("Start with 1 Run costs.R.")
# 1. We load the packages for greenhouse gas costs.
library(data.table)
library(readxl)
library(dplyr)
library(lubridate)

discount_rate <- 0.025 # We select the matching social costs for each discount rate.
base_year <- 2024

# 2. We calculate costs separately for CO2, CH4 and N2O.
# 3. We read annual dispatch results for existing and new plants.
file_path_1 <- "__PROJECT_ROOT__/2 Generation Expansion Model/5 Dispatch Curve/4 Final Results/1 Comprehensive Days Summary Results/Yearly_Facility_Level_Results.csv"
file_path_2 <- "__PROJECT_ROOT__/2 Generation Expansion Model/5 Dispatch Curve/4 Final Results/1 Comprehensive Days Summary Results/Yearly_Results.csv"
output_path <- "__PROJECT_ROOT__/3 Total Costs/9 Total Costs Results"

Yearly_Facility_Level_Results <- fread(file_path_1, select = c("Facility_Unit.ID", "Year", "Simulation", "Pathway", "total_CO2_tons"))
Yearly_Facility_Level_Results <- Yearly_Facility_Level_Results[Pathway %in% c("A", "D", "B1", "B2", "B3", "C1", "C2", "C3")]

Yearly_Results <- fread(file_path_2, select = c("Year", "Simulation", "Pathway", "New_Fossil_Fuel_TWh"))

# 4. We read the facility data for each plant group.
file_path <- "__PROJECT_ROOT__/2 Generation Expansion Model/2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/1 Fossil Fuels Facilities Data/Fossil_Fuel_Facilities_Data.csv"
GHG_Fuels_NPC <- fread(file_path)
file_path <-"__PROJECT_ROOT__/2 Generation Expansion Model/2 Generation/2 Fossil Generation/2 New Fossil Fuels/1 New Fossil Fuels Facilities Data/New_Fossil_Fuel_Facilities_Data.csv"
GHG_Fuels_NPC_new <- fread(file_path)
GHG_Fuels_NPC_new <- GHG_Fuels_NPC_new[1,]

# 5. We discount annual damages to the base year.
calculate_npv <- function(dt, rate, base_year, col) {
  npv <- sum(dt[[col]] / (1 + rate)^(dt[["Year"]] - base_year))
  return(npv)
}

cpi_data <- fredr(series_id = "CPIAUCSL", observation_start = as.Date("2000-01-01"), observation_end = as.Date("2024-01-01"))

# 6. We interpolate social costs between the first and last study years.
interpolate_cost <- function(year, start_year, end_year, start_cost, end_cost) {
  return(start_cost + (end_cost - start_cost) * (year - start_year) / (end_year - start_year))
}

# 7. We convert social costs from 2020 USD to January 2024 USD.
cpi_2024 <- filter(cpi_data, year(date) == 2024) %>% summarise(YearlyAvg = mean(value))
cpi_2020 <- filter(cpi_data, year(date) == 2020) %>% summarise(YearlyAvg = mean(value))

start_year <- 2025
end_year <- 2050

conversion_rate_2020_24 <- cpi_2024$YearlyAvg / cpi_2020$YearlyAvg

# 8. We use the 2023 report’s values for the selected discount rate. The default is 2.5%.
costs_2025 <- list(CO2 = 130 * conversion_rate_2020_24, CH4 = 1590 * conversion_rate_2020_24, N2O = 39972 * conversion_rate_2020_24)
costs_2050 <- list(CO2 = 205 * conversion_rate_2020_24, CH4 = 3547 * conversion_rate_2020_24, N2O = 65635 * conversion_rate_2020_24)

# 9. We calculate annual values for each gas.
GHG_Costs <- data.table(Year = start_year:end_year)
GHG_Costs[, `:=`(
  CO2_cost = interpolate_cost(Year, start_year, end_year, costs_2025$CO2, costs_2050$CO2),
  CH4_cost = interpolate_cost(Year, start_year, end_year, costs_2025$CH4, costs_2050$CH4),
  N2O_cost = interpolate_cost(Year, start_year, end_year, costs_2025$N2O, costs_2050$N2O)
)]

# 10. We use 2022 data for New England generators from the EPA Greenhouse Gas Reporting Program.
file_path <- "__PROJECT_ROOT__/4 External Data/U.S. EPA GHGRP/emissions_by_unit_and_fuel_type_c_d_aa_09_2023.xlsx"
sheet_name <- "UNIT_DATA"
EPA_GHG_2022 <- read_excel(file_path, sheet = sheet_name, skip = 6)
setDT(EPA_GHG_2022)

new_england_states <- c("CT", "ME", "MA", "NH", "RI", "VT")

EPA_GHG_2022 <- EPA_GHG_2022[
  `Industry Type (sectors)` == "Power Plants" &
    State %in% new_england_states &
    `Unit Type` == "Electricity Generator" &
    `Reporting Year` == 2022
]

# 11. We recover tonnes of CH4 and N2O from reported CO2 equivalents.
# 12. We divide by the AR4 100-year factors of 25 and 298, respectively (EPA 2022 emission factors, Table 11).
EPA_GHG_2022[, `Unit Methane (CH4) emissions` := `Unit Methane (CH4) emissions` / 25]
EPA_GHG_2022[, `Unit Nitrous Oxide (N2O) emissions` := `Unit Nitrous Oxide (N2O) emissions` / 298]
EPA_GHG_2022[, `:=`(
  CH4_CO2_ratio_non_biogenic = `Unit Methane (CH4) emissions` / `Unit CO2 emissions (non-biogenic)`,
  N2O_CO2_ratio_non_biogenic = `Unit Nitrous Oxide (N2O) emissions` / `Unit CO2 emissions (non-biogenic)`,
  CH4_CO2_ratio_biogenic = ifelse(`Unit Biogenic CO2 emissions (metric tons)` > 0,
                                  `Unit Methane (CH4) emissions` / `Unit Biogenic CO2 emissions (metric tons)`, NA),
  N2O_CO2_ratio_biogenic = ifelse(`Unit Biogenic CO2 emissions (metric tons)` > 0,
                                  `Unit Nitrous Oxide (N2O) emissions` / `Unit Biogenic CO2 emissions (metric tons)`, NA)
)]

# 13. We match emission ratios by facility and unit.
selected_cols <- EPA_GHG_2022[, .(Facility_Name = `Facility Name`, Unit_ID = `Unit Name`, CH4_CO2_ratio_non_biogenic, N2O_CO2_ratio_non_biogenic)]
GHG_Fuels_NPC <- selected_cols[GHG_Fuels_NPC, on = .(Facility_Name, Unit_ID), allow.cartesian = TRUE]

# 14. We group units by fuel and gas technology.
GHG_Fuels_NPC[, Fuel_Category := fcase(
  grepl("oil", Primary_Fuel_Type, ignore.case = TRUE), "Oil",
  grepl("coal", Primary_Fuel_Type, ignore.case = TRUE), "Coal",
  grepl("wood", Primary_Fuel_Type, ignore.case = TRUE), "Wood",
  grepl("gas", Primary_Fuel_Type, ignore.case = TRUE) & grepl("Combustion Turbine", Unit_Type, ignore.case = TRUE), "Gas_CT",
  grepl("gas", Primary_Fuel_Type, ignore.case = TRUE), "Gas_CC",
  default = "Other"
)]

mean_ratios <- GHG_Fuels_NPC[, .(
  mean_CH4_CO2_ratio_non_biogenic = mean(CH4_CO2_ratio_non_biogenic, na.rm = TRUE),
  mean_N2O_CO2_ratio_non_biogenic = mean(N2O_CO2_ratio_non_biogenic, na.rm = TRUE)
), by = Fuel_Category]

# 15. We use zero when a fuel group has no reported ratio.
mean_ratios[is.nan(mean_CH4_CO2_ratio_non_biogenic), mean_CH4_CO2_ratio_non_biogenic := 0]
mean_ratios[is.nan(mean_N2O_CO2_ratio_non_biogenic), mean_N2O_CO2_ratio_non_biogenic := 0]

# 16. We attach the fuel group averages to each unit.
GHG_Fuels_NPC <- merge(GHG_Fuels_NPC, mean_ratios, by = "Fuel_Category", all.x = TRUE)

# 17. We fill missing unit ratios with the corresponding fuel group averages.
GHG_Fuels_NPC[is.na(CH4_CO2_ratio_non_biogenic), CH4_CO2_ratio_non_biogenic := mean_CH4_CO2_ratio_non_biogenic]
GHG_Fuels_NPC[is.na(N2O_CO2_ratio_non_biogenic), N2O_CO2_ratio_non_biogenic := mean_N2O_CO2_ratio_non_biogenic]

# 18. We remove the temporary columns.
GHG_Fuels_NPC[, c("mean_CH4_CO2_ratio_non_biogenic", "mean_N2O_CO2_ratio_non_biogenic") := NULL]

# 19. We match unit ratios to annual dispatch by unit ID.
selected_cols <- GHG_Fuels_NPC[, .(Facility_Unit.ID, Unit_Type, Fuel_Category, CH4_CO2_ratio_non_biogenic, N2O_CO2_ratio_non_biogenic, mean_CO2_tons_MW, mean_CO2_tons_MW_estimate)]
Yearly_Facility_Level_Results <- selected_cols[, .(Facility_Unit.ID, CH4_CO2_ratio_non_biogenic,
  N2O_CO2_ratio_non_biogenic)][Yearly_Facility_Level_Results, on = "Facility_Unit.ID"]

# 20. We retain the original CAMPD short tons and convert CO2 to metric tonnes for valuation.
if(any(!is.finite(Yearly_Facility_Level_Results$total_CO2_tons)|Yearly_Facility_Level_Results$total_CO2_tons<0))stop("Missing/invalid dispatched CO2 mass before valuation")
Yearly_Facility_Level_Results[, total_CO2_short_tons := total_CO2_tons]
Yearly_Facility_Level_Results[, total_CO2_tons := total_CO2_short_tons * 0.90718474]

# 21. We estimate CH4 and N2O from the unit ratios and CO2 mass.
Yearly_Facility_Level_Results[, total_CH4_metric_tonnes := CH4_CO2_ratio_non_biogenic * total_CO2_tons]
Yearly_Facility_Level_Results[, total_N2O_metric_tonnes := N2O_CO2_ratio_non_biogenic * total_CO2_tons]

# 22. We sum each gas by year, simulation and pathway.
Yearly_Facility_Level_Results <- Yearly_Facility_Level_Results[, .(
  total_CO2_tons = sum(total_CO2_tons, na.rm = TRUE),
  total_CH4_metric_tonnes = sum(total_CH4_metric_tonnes, na.rm = TRUE),
  total_N2O_metric_tonnes = sum(total_N2O_metric_tonnes, na.rm = TRUE)
), by = .(Year, Simulation, Pathway)]

# 23. We multiply each gas mass by its own social cost and add the damages.
Yearly_Facility_Level_Results <- merge(Yearly_Facility_Level_Results, GHG_Costs, by = "Year", all.x = TRUE)
Yearly_Facility_Level_Results[, total_cost_GHG := total_CO2_tons * CO2_cost + total_CH4_metric_tonnes * CH4_cost + total_N2O_metric_tonnes * N2O_cost]

# 24. We calculate the present value of damages for a single simulation and pathway.
process_GHG <- function(sim, scen, data) {
  filtered_data <- data[Simulation == sim & Pathway == scen]
  npv <- calculate_npv(filtered_data, discount_rate, base_year, "total_cost_GHG")
  return(npv)
}

# 25. We apply the calculation to all existing plant results.
simulations <- unique(Yearly_Facility_Level_Results$Simulation)
Pathways <- unique(Yearly_Facility_Level_Results$Pathway)
npv_results <- list()

for (sim in simulations) {
  for (scen in Pathways) {
    npv <- process_GHG(sim, scen, Yearly_Facility_Level_Results)
    npv_results[[paste0(sim, "_", scen, "_Total_GHG_NPV")]] <- npv
  }
}

# 26. We combine the discounted costs for existing plants.
combined_npvs <- rbindlist(lapply(names(npv_results), function(name) {
  parts <- strsplit(name, "_")[[1]]
  data.table(Simulation = parts[1], Pathway = parts[2], NPV = npv_results[[name]])
}), fill = TRUE)

combined_npvs_sim <- copy(combined_npvs)
# 27. We apply the shared CO2 rate to new gas generation once.
# 28. We use combined-cycle gas ratios to estimate CH4 and N2O.
new_co2_rate <- unique(GHG_Fuels_NPC_new$mean_CO2_tons_MW)
if(length(new_co2_rate)!=1L||!is.finite(new_co2_rate)||new_co2_rate<0)stop("New-gas rates require an explicit unit generation allocation")
Yearly_Results$Fossil_new.CO2_tons <- new_co2_rate * Yearly_Results$New_Fossil_Fuel_TWh * 1e6 * 0.90718474
Yearly_Results$Fossil_new.CH4_metric_tonnes <- Yearly_Results$Fossil_new.CO2_tons * mean_ratios$mean_CH4_CO2_ratio_non_biogenic[mean_ratios$Fuel_Category == "Gas_CC"]
Yearly_Results$Fossil_new.N2O_metric_tonnes <- Yearly_Results$Fossil_new.CO2_tons * mean_ratios$mean_N2O_CO2_ratio_non_biogenic[mean_ratios$Fuel_Category == "Gas_CC"]
Yearly_Results$Fossil_new.CO2_tons_eq <- Yearly_Results$Fossil_new.CO2_tons + 25 * Yearly_Results$Fossil_new.CH4_metric_tonnes + 298 * Yearly_Results$Fossil_new.N2O_metric_tonnes

Yearly_Results_Summary <- Yearly_Results[, .(
  total_CO2_tons = sum(Fossil_new.CO2_tons, na.rm = TRUE),
  total_CH4_metric_tonnes = sum(Fossil_new.CH4_metric_tonnes, na.rm = TRUE),
  total_N2O_metric_tonnes = sum(Fossil_new.N2O_metric_tonnes, na.rm = TRUE),
  total_GHG_tons_CO2_eq = sum(Fossil_new.CO2_tons_eq, na.rm = TRUE)
), by = .(Year, Simulation, Pathway)]

Yearly_Results_Summary <- merge(Yearly_Results_Summary, GHG_Costs, by = "Year", all.x = TRUE)
Yearly_Results_Summary[, total_cost_GHG := total_CO2_tons * CO2_cost + total_CH4_metric_tonnes * CH4_cost + total_N2O_metric_tonnes * N2O_cost]

# 29. We identify the simulations and pathways for new gas generation.
simulations_summary <- unique(as.character(Yearly_Results_Summary$Simulation))
pathways_summary <- unique(as.character(Yearly_Results_Summary$Pathway))

# 30. We discount damages from new gas plants.
npv_results_hourly <- list()

for (sim in simulations_summary) {
  for (scen in pathways_summary) {
    npv <- process_GHG(sim, scen, Yearly_Results_Summary)
    npv_results_hourly[[paste0(sim, "_", scen, "_Total_GHG_NPV")]] <- npv
  }
}

# 31. We combine the discounted new plant costs.
combined_npvs_hourly <- rbindlist(lapply(names(npv_results_hourly), function(name) {
  parts <- strsplit(name, "_")[[1]]
  data.table(Simulation = parts[1], Pathway = parts[2], NPV_newNG = npv_results_hourly[[name]])
}), fill = TRUE)

combined_npvs_hourly_sim <- copy(combined_npvs_hourly)
# 32. We save the matched costs for each simulation.
combined_npvs_sim <- merge(combined_npvs_sim, combined_npvs_hourly_sim, by = c("Pathway", "Simulation"))
combined_npvs_sim$NPV <- combined_npvs_sim$NPV + combined_npvs_sim$NPV_newNG
combined_npvs_sim[, NPV_newNG := NULL ]

write.csv(combined_npvs_sim, file = file.path(output_path, "GHG_Emissions_per_simulation.csv"), row.names = FALSE)

# 33. We add existing and new generation damages within each simulation before finding the extremes.
combined_npvs <- combined_npvs_sim %>%
  group_by(Pathway) %>%
  summarise(
    NPV_max = max(NPV),
    NPV_mean = mean(NPV),
    NPV_min = min(NPV)
  )
write.csv(combined_npvs, file = file.path(output_path, "GHG_Emissions.csv"), row.names = FALSE)

combined_npvs_sim_summary <- combined_npvs_sim %>%
  group_by(Pathway) %>%
  summarise(
    NPV_max = max(NPV)/1e9,
    NPV_mean = mean(NPV)/1e9,
    NPV_min = min(NPV)/1e9
  )

