if (!isTRUE(getOption("phased.cost_runner", FALSE))) stop("Start with 1 Run costs.R.")
# 1. We load the package for Canadian hydropower costs.
library(data.table)

# 2. We discount annual costs to the base year.
calculate_npv <- function(dt, rate, base_year, col) {
  npv <- sum(dt[[col]] / (1 + rate)^(dt[["Year"]] - base_year))
  return(npv)
}

discount_rate <- 0.025 # We select the matching methane cost schedule for each discount rate.
base_year <- 2024
hydro_CF <- 65/100 # We assume a 65% capacity factor for Hydro-Québec generation.

# 3. We interpolate social costs between 2025 and 2050.
interpolate_cost <- function(year, start_year, end_year, start_cost, end_cost) {
  return(start_cost + (end_cost - start_cost) * (year - start_year) / (end_year - start_year))
}

# 4. We compare annual Québec deliveries in B3 with the paired B1 baseline.
pathway_B3 <- "B3"
file_path <- "__PROJECT_ROOT__/2 Generation Expansion Model/5 Dispatch Curve/4 Final Results/1 Comprehensive Days Summary Results/Yearly_Results.csv"
output_path <- "__PROJECT_ROOT__/3 Total Costs/9 Total Costs Results"

Yearly_Results <- as.data.table(fread(file_path))
Yearly_Results <- Yearly_Results[Pathway %in% c("B1", pathway_B3)]

# 5. We sum annual contract and spot deliveries from Québec.
required_imports <- c("Hours_present","Calibrated_Long_Term_Imports_HQ_TWh","Calibrated_Spot_Market_Imports_HQ_TWh",
                      "Calibrated_Import_NYISO_TWh","Calibrated_Import_NBSO_TWh")
if (!all(required_imports %in% names(Yearly_Results))) stop("Calibrated link import totals required")
Yearly_Results[, `:=`(
  Calibrated_QC_import_net_TWh=Calibrated_Long_Term_Imports_HQ_TWh+Calibrated_Spot_Market_Imports_HQ_TWh,
  Calibrated_NYISO_import_net_TWh=Calibrated_Import_NYISO_TWh,
  Calibrated_NBSO_import_net_TWh=Calibrated_Import_NBSO_TWh)]

# 6. We check for one record per simulation, year and pathway.
stopifnot(!anyDuplicated(Yearly_Results, by=c("Simulation","Pathway","Year")))
baseline_capacity_B1 <- Yearly_Results[Pathway == "B1", .(Simulation, Year,
  B1_QC_MWh = Calibrated_QC_import_net_TWh * 1e6)]
Yearly_Results <- Yearly_Results[Pathway == pathway_B3]
# 7. We use the same annual deliveries for both cost bounds.
Yearly_imports <- Yearly_Results[, .(
  Hours = Hours_present,
  Mean_imports_QC_MWh = mean(Calibrated_QC_import_net_TWh, na.rm = TRUE) * 1e6, # We convert TWh to MWh.
  Max_imports_QC_MWh = max(Calibrated_QC_import_net_TWh, na.rm = TRUE) * 1e6,
  Min_imports_QC_MWh = min(Calibrated_QC_import_net_TWh, na.rm = TRUE) * 1e6
), by = .(Simulation, Year, Pathway)]

# 8. We size generation from delivered MWh and the hours in each year, including leap days.
Hydropower <- merge(Yearly_imports, baseline_capacity_B1, by = c("Simulation", "Year"), all.x = TRUE)
stopifnot(!anyNA(Hydropower), all(Hydropower$Hours %in% c(8760, 8784)))
Hydropower[, Operating_MW := Mean_imports_QC_MWh / (Hours * hydro_CF)]
Hydropower[, Required_MW := pmax(0, Mean_imports_QC_MWh - B1_QC_MWh) / (Hours * hydro_CF)]

# 9. We charge for additions only when the extra generating MW above B1 reach a new peak.
setorder(Hydropower, Simulation, Pathway, Year)
Hydropower[, Built_MW := cummax(Required_MW), by=.(Simulation,Pathway)]
Hydropower[, Increase_hydro_MW := diff(c(0, Built_MW)), by=.(Simulation,Pathway)]

# 10. We convert January 2024 USD per kW to USD per MW for large hydropower plants.
# 11. We use the Hydro-Québec Romaine complex and AESO (2024, p. 120) for capital costs.
CAPEX_lower <- 3500 * 1000
CAPEX_upper <- 10000 * 1000

# 12. We use combined annual O&M from the 2024 Churchill Falls and Muskrat Falls accounts.
FOM_lower <- 10 * 1000
FOM_upper <- 50 * 1000
VOM_mean <- 0  # We already include variable costs in the annual O&M rate.

direct_costs <- list(
 Hydropower_QC = list(Upfront = c(CAPEX_lower, CAPEX_upper), Fixed_OM = c(FOM_lower, FOM_upper), Variable_OM = VOM_mean, Capacity_Factor = hydro_CF)
  )

# 13. We price additions for capital costs and operating MW for annual O&M.
BFL_costs_pathway_B3 <- data.table(Hydropower)
BFL_costs_pathway_B3$CAPEX_lower <- Hydropower$Increase_hydro_MW * direct_costs$Hydropower_QC$Upfront[1]
BFL_costs_pathway_B3$CAPEX_upper <- Hydropower$Increase_hydro_MW * direct_costs$Hydropower_QC$Upfront[2]
BFL_costs_pathway_B3$FOM_lower <- Hydropower$Operating_MW * direct_costs$Hydropower_QC$Fixed_OM[1]
BFL_costs_pathway_B3$FOM_upper <- Hydropower$Operating_MW * direct_costs$Hydropower_QC$Fixed_OM[2]
BFL_costs_pathway_B3$VOM_lower <- Hydropower$Min_imports_QC_MWh * VOM_mean
BFL_costs_pathway_B3$VOM_upper <- Hydropower$Max_imports_QC_MWh * VOM_mean

# 14. We discount both cost cases within each simulation.
npv_results <- rbindlist(lapply(c("Lower","Upper"),function(case) {
 suffix <- tolower(case)
 z <- BFL_costs_pathway_B3[, .(
  NPV_CAPEX=calculate_npv(.SD,discount_rate,base_year,paste0("CAPEX_",suffix)),
  NPV_FOM=calculate_npv(.SD,discount_rate,base_year,paste0("FOM_",suffix)),
  NPV_VOM=calculate_npv(.SD,discount_rate,base_year,paste0("VOM_",suffix))
 ),by=.(Simulation,Pathway)]
 z[,Cost_Type:=case];z
}))
stopifnot(!anyDuplicated(npv_results,by=c("Simulation","Pathway","Cost_Type")))

# 15. We save the discounted capital and operating costs.
write.csv(npv_results, file = file.path(output_path, "CAPEX_FOM_CAN_Hydro.csv"), row.names = FALSE)
npv_results_CAPEX_FOM <- npv_results

# 16. We estimate methane emissions from hydropower deliveries.
# 17. We select the methane emission factors.
# 18. We use Delwiche et al. (2022) for kg of CH4-C per MWh imported.
min_emission_factor <- 0.16
max_emission_factor <- 1.22

# 19. We use delivered MWh directly because the totals already cover the full year.
Yearly_imports[, Generation_MWh_Mean := Mean_imports_QC_MWh]
Yearly_imports[, Generation_MWh_Max  := Max_imports_QC_MWh]
Yearly_imports[, Generation_MWh_Min  := Min_imports_QC_MWh]

# 20. We calculate annual CH4-C and CH4 emissions.
# 21. We apply the lower and upper emission factors to all B3 deliveries from Québec.

Yearly_imports[, Annual_CH4_C_emissions_kg_Lower := Generation_MWh_Min * min_emission_factor]
Yearly_imports[, Annual_CH4_C_emissions_kg_Upper := Generation_MWh_Max * max_emission_factor]

# 22. We convert the mass of carbon in methane to the mass of methane.
conversion_factor <- 16 / 12
Yearly_imports[, Annual_CH4_emissions_kg_Lower := Annual_CH4_C_emissions_kg_Lower * conversion_factor]
Yearly_imports[, Annual_CH4_emissions_kg_Upper := Annual_CH4_C_emissions_kg_Upper * conversion_factor]

# 23. We convert kilograms to metric tonnes.
Yearly_imports[, Annual_CH4_emissions_tonnes_Lower := Annual_CH4_emissions_kg_Lower / 1000]
Yearly_imports[, Annual_CH4_emissions_tonnes_Upper := Annual_CH4_emissions_kg_Upper / 1000]

# 24. We adjust projected costs for inflation.
# 25. We use the same years as the import data.
start_year <- 2025
end_year   <- 2050

# 26. We use the CPI to convert 2020 dollars to January 2024 dollars.

cpi_data <- fredr(series_id = "CPIAUCSL", observation_start = as.Date("2000-01-01"), observation_end = as.Date("2024-01-01"))

cpi_2024 <- as.data.table(cpi_data)[year(date) == 2024, .(YearlyAvg = mean(value))]
cpi_2020 <- as.data.table(cpi_data)[year(date) == 2020, .(YearlyAvg = mean(value))]

conversion_rate_2020_24 <- cpi_2024$YearlyAvg / cpi_2020$YearlyAvg

# 27. We use the 2023 report’s values for the selected discount rate. The default is 2.5%.
costs_2025 <- list(CO2 = 130 * conversion_rate_2020_24, CH4 = 1590 * conversion_rate_2020_24, N2O = 39972 * conversion_rate_2020_24)
costs_2050 <- list(CO2 = 205 * conversion_rate_2020_24, CH4 = 3547 * conversion_rate_2020_24, N2O = 65635 * conversion_rate_2020_24)

# 28. We interpolate the annual cost of methane.
GHG_Costs <- data.table(Year = start_year:end_year)
GHG_Costs[, CH4_cost := interpolate_cost(Year, start_year, end_year, costs_2025$CH4, costs_2050$CH4)]

# 29. We match emissions to annual costs.
# 30. We keep the years in the import data.
emissions <- Yearly_imports[Year %in% (start_year:end_year),
                            .(Simulation,Pathway,Year, Annual_CH4_emissions_tonnes_Lower, Annual_CH4_emissions_tonnes_Upper)]

# 31. We match methane emissions to the social cost for the same year.
BFL_costs_pathway_B3_CH4_Lower <- merge(emissions[, .(Simulation,Pathway,Year, Annual_CH4_emissions_tonnes_Lower)],
                                        GHG_Costs,
                                        by = "Year")
BFL_costs_pathway_B3_CH4_Lower[, total_CH4_USD_Lower := CH4_cost * Annual_CH4_emissions_tonnes_Lower]

BFL_costs_pathway_B3_CH4_Upper <- merge(emissions[, .(Simulation,Pathway,Year, Annual_CH4_emissions_tonnes_Upper)],
                                        GHG_Costs,
                                        by = "Year")
BFL_costs_pathway_B3_CH4_Upper[, total_CH4_USD_Upper := CH4_cost * Annual_CH4_emissions_tonnes_Upper]

# 32. We drop incomplete records.
BFL_costs_pathway_B3_CH4_Lower <- na.omit(BFL_costs_pathway_B3_CH4_Lower)
BFL_costs_pathway_B3_CH4_Upper <- na.omit(BFL_costs_pathway_B3_CH4_Upper)

# 33. We calculate the present value of methane damages.
# 34. We discount estimated damages for both emission factors.
CH4_npv_lower <- BFL_costs_pathway_B3_CH4_Lower[, .(NPV_CH4_Lower = calculate_npv(.SD, discount_rate, base_year, "total_CH4_USD_Lower")),by=.(Simulation,Pathway)]
CH4_npv_upper <- BFL_costs_pathway_B3_CH4_Upper[, .(NPV_CH4_Upper = calculate_npv(.SD, discount_rate, base_year, "total_CH4_USD_Upper")),by=.(Simulation,Pathway)]

# 35. We match the two bounds by simulation and pathway.
CH4_npv <- merge(CH4_npv_lower, CH4_npv_upper, by=c("Simulation","Pathway"),all=TRUE)
stopifnot(!anyDuplicated(CH4_npv,by=c("Simulation","Pathway")),!anyNA(CH4_npv))

# 36. We save the results to CSV.
write.csv(CH4_npv, file = file.path(output_path, "CH4_CAN_Hydro.csv"), row.names = FALSE)

