# 1. We load the packages for variable O&M costs.
library(data.table)
library(readxl)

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

# 4. We use Calder et al. (2022), Table S4, for oil variable O&M in January 2024 USD per MWh.
# 5. We use the midpoint for the middle case and draw uniformly between the bounds in Module 13.
oil_vom <- data.table(scenario = ATB_scenarios, value = c(21.28, mean(c(21.28, 28.39)), 28.39))
oil_vom <- oil_vom[, .(core_metric_variable = 2025:2050), by = .(scenario, value)]
oil_vom[, `:=`(technology = "Oil", techdetail = "Petroleum", core_metric_case = "Market",
               crpyears = 30L, core_metric_parameter = "Variable O&M")]
ATBe <- rbind(ATBe, oil_vom, fill = TRUE)

# 6. We read annual generation for existing units and new gas plants.
file_path_1 <- "__PROJECT_ROOT__/2 Generation Expansion Model/5 Dispatch Curve/4 Final Results/1 Comprehensive Days Summary Results/Yearly_Facility_Level_Results.csv"
file_path_2 <- "__PROJECT_ROOT__/2 Generation Expansion Model/5 Dispatch Curve/4 Final Results/1 Comprehensive Days Summary Results/Yearly_Results.csv"
output_path <- "__PROJECT_ROOT__/3 Total Costs/9 Total Costs Results"

facility_columns <- c("Facility_Unit.ID", "Year", "Simulation", "Pathway", "Fuel_type_1", "total_generation_GWh")
Yearly_Facility_Level_Results <- as.data.table(fread(file_path_1, select = facility_columns))
Yearly_Facility_Level_Results <- Yearly_Facility_Level_Results[Pathway %in% c("A", "D", "B1", "B2", "B3", "C1", "C2", "C3")]

Yearly_Results <- as.data.table(fread(file_path_2))

# 7. We read the existing fleet and the new gas plant records.
file_path <- "__PROJECT_ROOT__/2 Generation Expansion Model/2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/1 Fossil Fuels Facilities Data/Fossil_Fuel_Facilities_Data.csv"
Fossil_Fuels_NPC <- fread(file_path)
file_path <-"__PROJECT_ROOT__/2 Generation Expansion Model/2 Generation/2 Fossil Generation/2 New Fossil Fuels/1 New Fossil Fuels Facilities Data/New_Fossil_Fuel_Facilities_Data.csv"
Fossil_Fuels_NPC_new <- fread(file_path)
Fossil_Fuels_NPC_new <- Fossil_Fuels_NPC_new[1,]

# 8. We match each existing unit to its annual generation.
selected_cols <- Fossil_Fuels_NPC[, .(Facility_Unit.ID, Unit_Type)]
Yearly_Facility_Level_Results <- selected_cols[Yearly_Facility_Level_Results, on = "Facility_Unit.ID"]
# 9. We classify units by fuel and gas turbine type.
Yearly_Facility_Level_Results[, Fuel_Category := fcase(
  grepl("oil", Fuel_type_1, ignore.case = TRUE), "Oil",
  grepl("coal", Fuel_type_1, ignore.case = TRUE), "Coal",
  grepl("wood", Fuel_type_1, ignore.case = TRUE), "Wood",
  grepl("gas", Fuel_type_1, ignore.case = TRUE) & grepl("Combustion Turbine", Unit_Type, ignore.case = TRUE), "Gas_CT",
  grepl("gas", Fuel_type_1, ignore.case = TRUE), "Gas_CC",
  default = "Other"
)]

# 10. We summarize generation by fuel, year and pathway.
Yearly_Facility_Level_Results <- Yearly_Facility_Level_Results[, .(
  Fossil_gen_MWh = sum(total_generation_GWh, na.rm = TRUE) * 1e3
), by = .(Year, Simulation, Pathway, Fuel_Category)]

Yearly_Facility_Level_Results <- Yearly_Facility_Level_Results[, .(
  Fossil_gen_MWh_mean = mean(Fossil_gen_MWh, na.rm = TRUE),
  Fossil_gen_MWh_max = max(Fossil_gen_MWh, na.rm = TRUE),
  Fossil_gen_MWh_min = min(Fossil_gen_MWh, na.rm = TRUE)
), by = .(Year, Pathway, Fuel_Category)]

# 11. We summarize annual output from new gas plants.
Yearly_Results_summary <- Yearly_Results[, .(
  Fossil_gen_MWh = sum(New_Fossil_Fuel_TWh, na.rm = TRUE) * 1e6,
  Fuel_Category = "Gas_CC"
), by = .(Year, Simulation, Pathway)]

Yearly_Results_summary <- Yearly_Results_summary[, .(
  Fossil_gen_MWh_mean = mean(Fossil_gen_MWh, na.rm = TRUE),
  Fossil_gen_MWh_max = max(Fossil_gen_MWh, na.rm = TRUE),
  Fossil_gen_MWh_min = min(Fossil_gen_MWh, na.rm = TRUE)
), by = .(Year, Pathway, Fuel_Category)]

# 12. We combine generation from existing and new plants.
Yearly_Facility_Level_Results <- rbind(Yearly_Facility_Level_Results, Yearly_Results_summary)
Yearly_Facility_Level_Results <- Yearly_Facility_Level_Results[, .(
  Fossil_gen_MWh_mean = sum(Fossil_gen_MWh_mean, na.rm = TRUE),
  Fossil_gen_MWh_max = sum(Fossil_gen_MWh_max, na.rm = TRUE),
  Fossil_gen_MWh_min = sum(Fossil_gen_MWh_min, na.rm = TRUE)
), by = .(Year, Pathway, Fuel_Category)]

# 13. We calculate variable O&M for each ATB scenario.
process_fossil <- function(technology, techdetail, dataset, column_name, pathway) {
  # 14. We identify the technology and generation column for this fuel.
  technology_filter <- technology
  techdetail_filter <- techdetail
  core_metric_case_filter <- "Market"
  crpyears_filter <- 30
  core_metric_variable_filter <- 2025

  # 15. We select annual variable O&M rates.
  tech_data <- ATBe[
    technology == technology_filter &
      techdetail == techdetail_filter &
      core_metric_case == core_metric_case_filter &
      crpyears == crpyears_filter &
      core_metric_variable >= core_metric_variable_filter
  ]

  var_om_data <- tech_data[core_metric_parameter == "Variable O&M"]

  filtered_dataset <- dataset[Pathway == pathway]
  var_om_data <- merge(var_om_data, filtered_dataset, by.x = "core_metric_variable", by.y = "Year")
  var_om_data[, Var_OM := get(column_name) * value] # We apply the rate per MWh.

  Var_om_npv <- numeric(length(ATB_scenarios))

  for (i in seq_along(ATB_scenarios)) {
    Var_om_scenario_data <- var_om_data[scenario == ATB_scenarios[i], .(core_metric_variable, Var_OM)]
    Var_om_npv[i] <- calculate_npv(Var_om_scenario_data, discount_rate, base_year)
  }

  names(Var_om_npv) <- ATB_scenarios

  list(Var_OM_NPV = Var_om_npv)
}

pathways <- unique(Yearly_Facility_Level_Results$Pathway)

# 16. We use coal IGCC without carbon capture and a separate rate for oil.
fossil_fuels <- list(
  list(tech = "Coal_FE", detail = "Coal-IGCC", column_name = "Fossil_gen_MWh_mean", fuel_type = "Coal"),
  list(tech = "Biopower", detail = "Dedicated", column_name = "Fossil_gen_MWh_mean", fuel_type = "Wood"),
  list(tech = "NaturalGas_FE", detail = "NG 1-on-1 Combined Cycle (H-Frame)", column_name = "Fossil_gen_MWh_mean", fuel_type = "Gas_CC"),
  list(tech = "NaturalGas_FE", detail = "NG Combustion Turbine (F-Frame)", column_name = "Fossil_gen_MWh_mean", fuel_type = "Gas_CT"),
  list(tech = "Oil", detail = "Petroleum", column_name = "Fossil_gen_MWh_mean", fuel_type = "Oil")
)

npv_results_fossil <- list()

for (scen in pathways) {
  for (fossil_info in fossil_fuels) {
    fossil_data <- Yearly_Facility_Level_Results[Fuel_Category == fossil_info$fuel_type]
    result <- process_fossil(fossil_info$tech, fossil_info$detail, fossil_data, fossil_info$column_name, scen)
    npv_results_fossil[[paste0(scen, "_", fossil_info$fuel_type, "_VOM_NPV")]] <- result$Var_OM_NPV
  }
}

# 17. We combine discounted variable O&M by technology and pathway.
combined_npvs_fossil <- rbindlist(lapply(names(npv_results_fossil), function(name) {
  parts <- strsplit(name, "_")[[1]]
  # 18. We preserve both parts of each gas technology name.
  technology <- ifelse(parts[2] == "Gas", paste(parts[2], parts[3], sep = "_"), parts[2])
  atb_scenario <- ifelse(technology == "Gas_CC" | technology == "Gas_CT", parts[4], parts[3])
  data.table(Pathway = parts[1], ATB_Scenario = ATB_scenarios, NPV = npv_results_fossil[[name]], Technology = technology)
}), fill = TRUE)

combined_npvs_fossil <- combined_npvs_fossil[NPV != 0,]

combined_npvs_summary_2 <- combined_npvs_fossil[NPV != 0, .(
  mean_NPV = mean(NPV, na.rm = TRUE)/1e9,
  sd_NPV = sd(NPV, na.rm = TRUE)/1e9
), by = .(Pathway, Technology)]

combined_npvs_summary_again_2 <- combined_npvs_summary_2[, .(
  sum_NPV = sum(mean_NPV, na.rm = TRUE)
), by = .(Pathway)]

# 19. We save the summary of discounted variable O&M.
fwrite(combined_npvs_fossil, file = file.path(output_path, "VOM_Fossil.csv"), row.names = FALSE)

# 20. We assemble annual generation for each simulation.
# 21. We read the facility records with their simulation IDs.
rawFLLR <- as.data.table(fread(file_path_1, select = facility_columns))
rawFLLR <- selected_cols[rawFLLR, on = "Facility_Unit.ID"]
rawFLLR[, Fuel_Category := fcase(
  grepl("oil", Fuel_type_1, ignore.case = TRUE), "Oil",
  grepl("coal", Fuel_type_1, ignore.case = TRUE), "Coal",
  grepl("wood", Fuel_type_1, ignore.case = TRUE), "Wood",
  grepl("gas", Fuel_type_1, ignore.case = TRUE) & grepl("Combustion Turbine", Unit_Type, ignore.case = TRUE), "Gas_CT",
  grepl("gas", Fuel_type_1, ignore.case = TRUE), "Gas_CC",
  default = "Other"
)]
# 22. We total existing generation within each simulation.
gen_old <- rawFLLR[, .(
  Fossil_gen_MWh = sum(total_generation_GWh, na.rm = TRUE) * 1e3
), by = .(Year, Simulation, Pathway, Fuel_Category)]

# 23. We include annual generation from new gas plants.
gen_new <- Yearly_Results[, .(
  Fossil_gen_MWh = sum(New_Fossil_Fuel_TWh, na.rm = TRUE) * 1e6
), by = .(Year, Simulation, Pathway)]
gen_new[, Fuel_Category := "Gas_CC"]

# 24. We combine existing and new generation.
gen_by_sim_all <- rbindlist(list(gen_old, gen_new), use.names = TRUE, fill = TRUE)

# 25. We discount variable O&M for each simulation and ATB scenario.
npv_results_by_sim <- list()

for (scen in pathways) {
  for (fossil_info in fossil_fuels) {
    # 26. We select the pathway and fuel.
    fossil_data_sim <- gen_by_sim_all[
      Pathway == scen & Fuel_Category == fossil_info$fuel_type
    ]
    if (nrow(fossil_data_sim)==0) next

    # 27. We retrieve annual variable O&M rates for the selected technology.
    tech_data <- ATBe[
      technology       == fossil_info$tech &
        techdetail       == fossil_info$detail &
        core_metric_case == "Market" &
        crpyears         == 30 &
        core_metric_variable >= base_year
    ]
    var_om_param <- tech_data[core_metric_parameter == "Variable O&M"]

    # 28. We match generation and rates by year.
    merged_sim <- merge(
      var_om_param,
      fossil_data_sim,
      by.x = "core_metric_variable",
      by.y = "Year",
      allow.cartesian = TRUE
    )
    merged_sim[, Var_OM := Fossil_gen_MWh * value]  # We multiply MWh by USD per MWh.

    # 29. We discount the annual amounts for each scenario and simulation.
    npv_sim <- merged_sim[
      , .(NPV = sum(
        Var_OM / (1 + discount_rate)^(core_metric_variable - base_year),
        na.rm = TRUE
      )
      ), by = .(scenario, Simulation)
    ]
    npv_sim[, `:=`(
      Pathway    = scen,
      Technology = fossil_info$fuel_type
    )]

    npv_results_by_sim[[paste0(scen, "_", fossil_info$fuel_type)]] <- npv_sim
  }
}

# 30. We combine and save the simulation results.
combined_npvs_by_sim <- rbindlist(npv_results_by_sim, use.names = TRUE, fill = TRUE)
fwrite(
  combined_npvs_by_sim,
  file = file.path(output_path, "VOM_Fossil_by_Simulation.csv"),
  row.names = FALSE
)

