# 1. We load the packages for non-fossil plant and storage costs.
library(data.table)
library(readxl)
library(tidyr)
library(dplyr)

# 2. We discount annual costs to the base year.
calculate_npv <- function(dt, rate, base_year) {
  npv <- sum(dt[, 2] / (1 + rate)^(dt[, 1] - base_year))
  return(npv)
}

discount_rate <- 0.025
base_year <- 2024

# 3. We read the ATB cost estimates.
ATBe <- fread("__PROJECT_ROOT__/4 External Data/NREL ATB/ATBe_2024.csv")
ATB_scenarios <- c("Advanced", "Moderate", "Conservative")

# 4. We read installed capacity from the pathway workbook.
file_path <- "__PROJECT_ROOT__/1 Decarbonization Pathways/Decarbonization_Pathways.xlsx"
sheet_names <- excel_sheets(file_path)
data_tables <- list()
# 5. We use the sheet name to identify each pathway.
for (sheet in sheet_names) {
  sheet_data <- as.data.table(read_excel(file_path, sheet = sheet))
  sheet_data[, Pathway := sheet]
  data_tables[[sheet]] <- sheet_data
}
decarbonization_pathways <- rbindlist(data_tables, fill = TRUE)
setorder(decarbonization_pathways, Pathway, Year)

# 6. We estimate capital costs for additions and fixed O&M for installed capacity.
process_non_fossil <- function(tech_info, dataset) {
  # 7. We select the technology, capacity column and ATB assumptions.
  technology_filter <- tech_info[[1]]
  techdetail_filter <- tech_info[[2]]
  column_name <- tech_info[[3]]
  core_metric_case_filter <- "Market"
  crpyears_filter <- 30
  core_metric_variable_filter <- 2025

  # 8. We use ATB Market estimates for the study years.
  tech_data <- ATBe[
    technology == technology_filter &
      techdetail == techdetail_filter &
      core_metric_case == core_metric_case_filter &
      crpyears == crpyears_filter &
      core_metric_variable >= core_metric_variable_filter
  ]

  capex_data <- tech_data[core_metric_parameter == "CAPEX"]
  fixed_om_data <- tech_data[core_metric_parameter == "Fixed O&M"]

  dataset[, new_capacity := get(column_name) - shift(get(column_name), 1, type = "lag")]
  dataset[1, new_capacity := 0]

  capex_data <- merge(capex_data, dataset, by.x = "core_metric_variable", by.y = "Year")
  capex_data[, CAPEX := new_capacity * value * 1000] # We convert new MW to kW.

  fixed_om_data <- merge(fixed_om_data, dataset, by.x = "core_metric_variable", by.y = "Year")
  fixed_om_data[, Fixed_OM := get(column_name) * value * 1000] # We convert operating MW to kW.

  capex_npv <- numeric(length(ATB_scenarios))
  fixed_om_npv <- numeric(length(ATB_scenarios))

  for (i in seq_along(ATB_scenarios)) {
    capex_scenario_data <- capex_data[scenario == ATB_scenarios[i], .(core_metric_variable, CAPEX)]
    capex_npv[i] <- calculate_npv(capex_scenario_data, discount_rate, base_year)

    fixed_om_scenario_data <- fixed_om_data[scenario == ATB_scenarios[i], .(core_metric_variable, Fixed_OM)]
    fixed_om_npv[i] <- calculate_npv(fixed_om_scenario_data, discount_rate, base_year)
  }

  names(capex_npv) <- ATB_scenarios
  names(fixed_om_npv) <- ATB_scenarios

  list(CAPEX_NPV = capex_npv, Fixed_OM_NPV = fixed_om_npv)
}

# 9. We match each technology to its capacity column and ATB category.
# 10. We use utility-scale battery costs for eight hours of storage.
technologies <- list(
  list(tech = "UtilityPV", detail = "Class5", column_name = "Solar"),
  list(tech = "LandbasedWind", detail = "Class4", column_name = "Onshore Wind"),
  list(tech = "OffShoreWind", detail = "Class4", column_name = "Offshore Wind"),
  list(tech = "Utility-Scale Battery Storage", detail = "8Hr Battery Storage", column_name = "Storage"),
  list(tech = "Nuclear", detail = "Nuclear - Large", column_name = "Nuclear"),
  list(tech = "Nuclear", detail = "Nuclear - Small", column_name = "SMR"),
  list(tech = "Hydropower", detail = "NSD1",  column_name = "Hydropower"),
  list(tech = "Biopower", detail = "Dedicated", column_name = "Biomass")
)

pathways <- unique(decarbonization_pathways$Pathway)
results <- list()
for (pathway in pathways) {
  for (tech_info in technologies) {
    filtered_data <- decarbonization_pathways[Pathway == pathway, ]
    result <- process_non_fossil(tech_info, filtered_data)
    results[[paste0(pathway, "_CAPEX_", tech_info$column_name)]] <- result$CAPEX_NPV
    results[[paste0(pathway, "_FOM_", tech_info$column_name)]] <- result$Fixed_OM_NPV
  }
}

# 11. We identify the scenario, cost type and technology in each result.
extract_info <- function(name) {
  parts <- unlist(strsplit(name, "_"))
  scenario <- ifelse(parts[length(parts)] %in% c("S1", "S2", "S3"), parts[length(parts)], "S1-3")
  technology <- name
  return(list(Scenario = scenario, Technology = technology, Pathway = pathway))
}

# 12. We combine the discounted costs across pathways and technologies.
combined_npvs <- rbindlist(lapply(names(results), function(name) {
  parts <- unlist(strsplit(name, "_"))
  data.table(Pathway = parts[1], Cost_Type = parts[2], Technology = parts[3], ATB_Scenario = names(results[[name]]), NPV = results[[name]])
}), fill = TRUE)

combined_npvs_summary <- combined_npvs[NPV != 0, .(
  mean_NPV = mean(NPV, na.rm = TRUE)/1e9,
  sd_NPV = sd(NPV, na.rm = TRUE)/1e9
), by = .(Pathway, Cost_Type, Technology)]

combined_npvs_summary_more <- combined_npvs_summary[, .(
  sum_NPV = sum(mean_NPV, na.rm = TRUE)
), by = .(Pathway, Cost_Type)]

# 13. We save the discounted costs for Module 13.
write.csv(combined_npvs, file = "__PROJECT_ROOT__/3 Total Costs/9 Total Costs Results/CAPEX_Fixed_Non_Fossil.csv", row.names = FALSE)
