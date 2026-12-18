if (!isTRUE(getOption("phased.cost_runner", FALSE))) stop("Start with 1 Run costs.R.")
# 1. We load the packages for intertie costs.
library(data.table)
library(readxl)

# 2. We discount annual infrastructure costs to the base year.
calculate_npv <- function(dt, rate, base_year, col) {
  npv <- sum(dt[[col]] / (1 + rate)^(dt[['Year']] - base_year))
  return(npv)
}

discount_rate <- 0.025
base_year <- 2024

# 3. We read installed intertie capacity from the pathway workbook.
file_path <- "__PROJECT_ROOT__/1 Decarbonization Pathways/Decarbonization_Pathways.xlsx"
sheet_names <- excel_sheets(file_path)
data_tables <- list()
# 4. We use each sheet name to identify the pathway.
for (sheet in sheet_names) {
  sheet_data <- as.data.table(read_excel(file_path, sheet = sheet))
  sheet_data[, Pathway := sheet]
  data_tables[[sheet]] <- sheet_data
}
decarbonization_pathways <- rbindlist(data_tables, fill = TRUE)
setorder(decarbonization_pathways, Pathway, Year)

# 5. We calculate annual changes in MW for each intertie.
import_columns <- c("Imports QC", "Imports NYISO", "Imports NBSO")
for (col in import_columns) {
  new_col_name <- paste0("new_capacity_", gsub(" ", "_", col))
  decarbonization_pathways[, (new_col_name) := get(col) - shift(get(col), 1, type = "lag"), by = Pathway]
  decarbonization_pathways[is.na(get(new_col_name)), (new_col_name) := 0]
}

decarbonization_pathways[, new_capacity := round(new_capacity_Imports_QC + new_capacity_Imports_NYISO + new_capacity_Imports_NBSO, 2)]
decarbonization_pathways[, total_capacity := round(`Imports QC` + `Imports NYISO` + `Imports NBSO`, 2)]

# 6. We use 2024 as the baseline for additions and value costs from 2025 through 2050.
decarbonization_pathways <- decarbonization_pathways[Year >= 2025 & Year <= 2050]

# 7. We use New England Clean Energy Connect estimates for both cost ranges.
CAPEX_cost_lower <- 0.7e6 # We use USD per MW for construction.
CAPEX_cost_upper <- 1e6
FOM_cost_lower <- 700  # We use USD per MW per year for fixed O&M.
FOM_cost_upper <- 1e3

# 8. We apply the lower construction rate to added MW.
decarbonization_pathways[, CAPEX_lower := new_capacity * CAPEX_cost_lower]

# 9. We apply the lower fixed O&M rate to all operating MW.
decarbonization_pathways[, FOM_lower := total_capacity * FOM_cost_lower]

# 10. We apply the upper construction rate to added MW.
decarbonization_pathways[, CAPEX_upper := new_capacity * CAPEX_cost_upper]

# 11. We apply the upper fixed O&M rate to all operating MW.
decarbonization_pathways[, FOM_upper := total_capacity * FOM_cost_upper]

# 12. We discount the lower estimates for each pathway.
capex_npv_lower <- decarbonization_pathways[, .(NPV_CAPEX_Lower = calculate_npv(.SD, discount_rate, base_year, "CAPEX_lower")), by = Pathway]
fom_npv_lower <- decarbonization_pathways[, .(NPV_FOM_Lower = calculate_npv(.SD, discount_rate, base_year, "FOM_lower")), by = Pathway]

# 13. We discount the upper estimates for each pathway.
capex_npv_upper <- decarbonization_pathways[, .(NPV_CAPEX_Upper = calculate_npv(.SD, discount_rate, base_year, "CAPEX_upper")), by = Pathway]
fom_npv_upper <- decarbonization_pathways[, .(NPV_FOM_Upper = calculate_npv(.SD, discount_rate, base_year, "FOM_upper")), by = Pathway]

# 14. We pair capital and operating costs by pathway.
npv_results_lower <- merge(capex_npv_lower, fom_npv_lower, by = "Pathway")
npv_results_upper <- merge(capex_npv_upper, fom_npv_upper, by = "Pathway")

# 15. We use the same column names for both cases.
setnames(npv_results_lower, c("NPV_CAPEX_Lower", "NPV_FOM_Lower"), c("NPV_CAPEX", "NPV_FOM"))
setnames(npv_results_upper, c("NPV_CAPEX_Upper", "NPV_FOM_Upper"), c("NPV_CAPEX", "NPV_FOM"))

# 16. We label each cost case before combining the tables.
npv_results_lower[, Cost_Type := "Lower"]
npv_results_upper[, Cost_Type := "Upper"]

# 17. We combine the two cases and summarize costs in billions of dollars.
npv_results <- rbind(npv_results_lower, npv_results_upper)

combined_npvs_summary <- npv_results[, .(
  mean_CAPEX = mean(NPV_CAPEX, na.rm = TRUE)/1e9,
  mean_FOM = mean(NPV_FOM, na.rm = TRUE)/1e9
), by = .(Pathway, Cost_Type)]

# 18. We save the discounted cost bounds for Module 13.
write.csv(npv_results, file = "__PROJECT_ROOT__/3 Total Costs/9 Total Costs Results/CAPEX_FOM_Imports.csv", row.names = FALSE)
