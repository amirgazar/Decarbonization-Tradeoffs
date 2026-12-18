if (!isTRUE(getOption("phased.cost_runner", FALSE))) stop("Start with 1 Run costs.R.")
# 1. We load the packages for fossil plant costs.
library(data.table)
library(readxl)
library(dplyr)
library(lubridate)

# 2. We discount each annual cost to the base year.
calculate_npv <- function(dt, rate, base_year) {
  npv <- sum(dt[,2] / (1 + rate)^(dt[,1] - base_year))
  return(npv)
}

discount_rate <- 0.025
base_year <- 2024

# 3. We read the ATB cost estimates.
ATBe <- fread("__PROJECT_ROOT__/4 External Data/NREL ATB/ATBe_2024.csv")
ATB_scenarios <- c("Advanced", "Moderate", "Conservative")

# 4. We group existing plants by fuel and separate the two gas technologies.
Fossil_Fuels_NPC <- fread("__PROJECT_ROOT__/2 Generation Expansion Model/2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/1 Fossil Fuels Facilities Data/Fossil_Fuel_Facilities_Data.csv")
# 5. We exclude units that retired before 2025 from every pathway.
Fossil_Fuels_NPC <- Fossil_Fuels_NPC[Retirement_year >= 2025]

Coal_NPC <- Fossil_Fuels_NPC[grepl("Coal", Primary_Fuel_Type, ignore.case = TRUE)]
Wood_NPC <- Fossil_Fuels_NPC[grepl("Wood", Primary_Fuel_Type, ignore.case = TRUE)]
Oil_NPC <- Fossil_Fuels_NPC[grepl("Oil", Primary_Fuel_Type, ignore.case = TRUE)]
Gas_CC_NPC <- Fossil_Fuels_NPC[grepl("Gas", Fossil_Fuels_NPC$Primary_Fuel_Type, ignore.case = TRUE) &
                                 grepl("Combined Cycle", Fossil_Fuels_NPC$Unit_Type, ignore.case = TRUE), ]
Gas_CT_NPC <-  Fossil_Fuels_NPC[grepl("Gas", Fossil_Fuels_NPC$Primary_Fuel_Type, ignore.case = TRUE) &
                                  !grepl("Combined Cycle", Fossil_Fuels_NPC$Unit_Type, ignore.case = TRUE), ]

# 6. We model all new fossil plants as combined-cycle gas plants.
New_Fossil_Fuels_NPC <- fread("__PROJECT_ROOT__/2 Generation Expansion Model/2 Generation/2 Fossil Generation/2 New Fossil Fuels/1 New Fossil Fuels Facilities Data/New_Fossil_Fuel_Facilities_Data.csv")

# 7. We create an annual capacity table for each fuel group.
create_annual_data_table <- function(start_year, end_year) {
  data.table(Year = start_year:end_year, Estimated_NameplateCapacity_MW = 0)
}

Coal_NPC_annual <- create_annual_data_table(2025, 2050)
Wood_NPC_annual <- create_annual_data_table(2025, 2050)
Gas_CC_NPC_annual <- create_annual_data_table(2025, 2050)
Gas_CT_NPC_annual <- create_annual_data_table(2025, 2050)
Oil_NPC_annual <- create_annual_data_table(2025, 2050)

# 8. We calculate capacity with and without scheduled retirements.
calculate_capacity <- function(fuel_subset, result_table) {
  retirement_timing <- Sys.getenv("PHASED_RETIREMENT_TIMING", "end_of_year_BC")
  stopifnot(retirement_timing %in% c("start_of_year_BC","end_of_year_BC","legacy_end"))
  for (year in start_year:end_year) {
    # 9. We keep the starting fleet in A and D.
    total_capacity_no_retirements <- sum(fuel_subset$Estimated_NameplateCapacity_MW, na.rm = TRUE)

    # 10. We include fixed O&M through December 31 of the retirement year in B and C.
    cutoff <- year - as.integer(retirement_timing != "start_of_year_BC")
    total_capacity <- sum(fuel_subset[Retirement_year > cutoff, Estimated_NameplateCapacity_MW], na.rm = TRUE)

    # 11. We save both capacity estimates for this year.
    result_table[Year == as.integer(year), `:=`(
      Estimated_NameplateCapacity_MW = total_capacity,
      Estimated_NameplateCapacity_MW_no_retirements = total_capacity_no_retirements
    )]
  }
}

start_year <- 2025
end_year <- 2050

calculate_capacity(Coal_NPC, Coal_NPC_annual)
calculate_capacity(Wood_NPC, Wood_NPC_annual)
calculate_capacity(Gas_CC_NPC, Gas_CC_NPC_annual)
calculate_capacity(Gas_CT_NPC, Gas_CT_NPC_annual)
calculate_capacity(Oil_NPC, Oil_NPC_annual)

# 12. We count new gas capacity from the year each plant starts operating.
New_Fossil_Fuels_NPC[, Year := as.integer(format(Commercial_Operation_Date, "%Y"))]
New_Fossil_Fuels_NPC <- New_Fossil_Fuels_NPC[, .(NewNGCC_NameplateCapacity_MW = sum(Estimated_NameplateCapacity_MW, na.rm = TRUE)), by = Year]
New_Fossil_Fuels_NPC[, Total.NewNGCC_NameplateCapacity_MW := (cumsum(NewNGCC_NameplateCapacity_MW))]

# 13. We join annual additions and cumulative capacity to the existing fleet.
Gas_CC_NPC_annual <- merge(Gas_CC_NPC_annual, New_Fossil_Fuels_NPC, by = "Year", all.x = TRUE)

# 14. We include new gas plants in D and apply scheduled retirements in B and C.
Gas_CC_NPC_annual <- Gas_CC_NPC_annual %>%
  dplyr::select(Year,
                Estimated_NameplateCapacity_MW,
                Estimated_NameplateCapacity_MW_no_retirements,
                Total.NewNGCC_NameplateCapacity_MW,
                NewNGCC_NameplateCapacity_MW) %>%
  mutate(
    B_C_FOM = Estimated_NameplateCapacity_MW,
    A_FOM = Estimated_NameplateCapacity_MW_no_retirements,
    D_FOM = rowSums(across(c(Estimated_NameplateCapacity_MW_no_retirements, Total.NewNGCC_NameplateCapacity_MW)), na.rm = TRUE),
    D_CAPEX = NewNGCC_NameplateCapacity_MW
  )

# 15. We keep operating capacity for fixed O&M and new capacity for capital costs.
Gas_CC_NPC_annual <- Gas_CC_NPC_annual %>%
  dplyr::select(Year, B_C_FOM, A_FOM, D_FOM, D_CAPEX) %>%
  # 16. We set additions to zero in years with no new gas plants.
  mutate(D_CAPEX = if_else(is.na(D_CAPEX), 0, D_CAPEX))

# 17. We calculate the present value of fixed O&M for each ATB scenario.
calculate_fixed_om_npv <- function(fuel_data, atb_data, atb_scenarios, discount_rate, base_year) {
  fixed_npv <- data.table(Scenario = character(), Pathway = character(), NPV = numeric())

  for (i in seq_along(atb_scenarios)) {
    # 18. We match the annual O&M rates to installed capacity.
    scenario_data <- merge(atb_data[scenario == atb_scenarios[i]], fuel_data, by.x = "core_metric_variable", by.y = "Year")

    # 19. We convert MW to kW before applying the annual rate per kW.
    scenario_data[, B_C_Fixed_OM := Estimated_NameplateCapacity_MW * value * 1000]
    scenario_data[, A_D_Fixed_OM := Estimated_NameplateCapacity_MW_no_retirements * value * 1000]

    # 20. We discount fixed O&M for both retirement schedules.
    B_C_npv <- calculate_npv(scenario_data[, .(core_metric_variable, B_C_Fixed_OM)], discount_rate, base_year)
    A_D_npv <- calculate_npv(scenario_data[, .(core_metric_variable, A_D_Fixed_OM)], discount_rate, base_year)

    # 21. We record each pathway group separately.
    fixed_npv <- rbind(fixed_npv,
                       data.table(Scenario = atb_scenarios[i], Pathway = "B_C", NPV = B_C_npv))
    fixed_npv <- rbind(fixed_npv,
                       data.table(Scenario = atb_scenarios[i], Pathway = "A_D", NPV = A_D_npv))
  }

  return(fixed_npv)
}

# 22. We calculate fixed O&M for coal, wood, gas turbines and oil.
fuel_types <- c("Coal", "Wood", "Gas_CT", "Oil")
npv_results <- list()
for (fuel in fuel_types) {
  # 23. We use the gas turbine rate for oil plants only for fixed O&M.
  technology_filter <- switch(fuel,
                              Coal = "Coal_FE",
                              Wood = "Biopower",
                              Gas_CT = "NaturalGas_FE",
                              Oil = "NaturalGas_FE")

  techdetail_filter <- switch(fuel,
                               Coal = "Coal-IGCC",
                               Wood = "Dedicated",
                               Gas_CT = "NG Combustion Turbine (F-Frame)",
                               Oil = "NG Combustion Turbine (F-Frame)")

  core_metric_case_filter <- "Market"
  crpyears_filter <- 30
  core_metric_variable_filter <- 2025
  maturity_filter <- "Y"
  core_metric_parameter_filter <- "Fixed O&M"

  # 24. We select the fixed O&M rates for this fuel.
  atb_data_FOM <- ATBe[
    technology == technology_filter &
      techdetail == techdetail_filter &
      core_metric_case == core_metric_case_filter &
      crpyears == crpyears_filter &
      maturity == maturity_filter &
      core_metric_variable >= core_metric_variable_filter &
      core_metric_parameter == core_metric_parameter_filter
  ]

  fixed_npv <- calculate_fixed_om_npv(get(paste0(fuel, "_NPC_annual")), atb_data_FOM,
                                      ATB_scenarios, discount_rate, base_year)
  npv_results[[paste0(fuel, "_fixed_NPV")]] <- fixed_npv
}

# 25. We calculate fixed O&M and capital costs for combined-cycle gas plants.
core_metric_case_filter <- "Market"
crpyears_filter <- 30
core_metric_variable_filter <- 2025
maturity_filter <- "Y"
core_metric_parameter_filter <- "Fixed O&M"
technology_filter <- "NaturalGas_FE"
techdetail_filter <- "NG 1-on-1 Combined Cycle (H-Frame)"

# 26. We select separate ATB rates for operating capacity and new capacity.
atb_data_FOM <- ATBe[
  technology == technology_filter &
    techdetail == techdetail_filter &
    core_metric_case == core_metric_case_filter &
    crpyears == crpyears_filter &
    maturity == maturity_filter &
    core_metric_variable >= core_metric_variable_filter &
    core_metric_parameter == core_metric_parameter_filter
]

core_metric_parameter_filter <- "CAPEX"
atb_data_CAPEX <- ATBe[
  technology == technology_filter &
    techdetail == techdetail_filter &
    core_metric_case == core_metric_case_filter &
    crpyears == crpyears_filter &
    core_metric_variable >= core_metric_variable_filter &
    core_metric_parameter == core_metric_parameter_filter
]

gas_CC_npv <- data.table(Scenario = character(), Cost_Type =  character(), Pathway = character(), Fuel = character(), NPV = numeric())

for (i in seq_along(ATB_scenarios)) {
  # 27. We match the annual rates to the capacity schedule.
  scenario_data <- merge(atb_data_FOM[scenario == ATB_scenarios[i]], Gas_CC_NPC_annual, by.x = "core_metric_variable", by.y = "Year")

  # 28. We convert MW to kW before applying annual fixed O&M rates.
  scenario_data[, B_C_Fixed_OM := B_C_FOM * value * 1000]
  scenario_data[, A_Fixed_OM := A_FOM * value * 1000]
  scenario_data[, D_Fixed_OM := D_FOM * value * 1000]

  # 29. We discount fixed O&M for each pathway group.
  B_C_npv <- calculate_npv(scenario_data[, .(core_metric_variable, B_C_Fixed_OM)], discount_rate, base_year)
  A_npv <- calculate_npv(scenario_data[, .(core_metric_variable, A_Fixed_OM)], discount_rate, base_year)
  D_npv <- calculate_npv(scenario_data[, .(core_metric_variable, D_Fixed_OM)], discount_rate, base_year)

  # 30. We charge D for each new plant in its first operating year.
  scenario_data <- merge(atb_data_CAPEX[scenario == ATB_scenarios[i]], Gas_CC_NPC_annual, by.x = "core_metric_variable", by.y = "Year")
  scenario_data[, D_CAPEX := D_CAPEX * value * 1000]
  D_CAPEX_npv <- calculate_npv(scenario_data[, .(core_metric_variable, D_CAPEX)], discount_rate, base_year)

  # 31. We record combined-cycle gas costs by pathway and cost type.
  gas_CC_npv <- rbind(gas_CC_npv,
                          data.table(Scenario = ATB_scenarios[i], Pathway = "B_C", Cost_Type = "FOM", Fuel = "Gas_CC", NPV = B_C_npv))
  gas_CC_npv <- rbind(gas_CC_npv,
                          data.table(Scenario = ATB_scenarios[i], Pathway = "A", Cost_Type = "FOM", Fuel = "Gas_CC", NPV = A_npv))
  gas_CC_npv <- rbind(gas_CC_npv,
                          data.table(Scenario = ATB_scenarios[i], Pathway = "D", Cost_Type = "FOM", Fuel = "Gas_CC", NPV = D_npv))
  gas_CC_npv <- rbind(gas_CC_npv,
                      data.table(Scenario = ATB_scenarios[i], Pathway = "D", Cost_Type = "CAPEX", Fuel = "Gas_CC", NPV = D_CAPEX_npv))
}

# 32. We identify pathways that share the same combined-cycle capacity.
pathway_expansion <- list(
  "A" = c("A"),
  "D" = c("D"),
  "B_C" = c("B1", "B2", "B3", "C1", "C2", "C3")
)

# 33. We give each pathway its group estimate.
expanded_gas_CC_npv <- gas_CC_npv[, .(
  Pathway = unlist(pathway_expansion[Pathway]),
  Scenario,
  NPV,
  Cost_Type,
  Fuel
), by = .(rowid = .I)]

expanded_gas_CC_npv[, I := NULL]

# 34. We collect fixed O&M for the other fuel groups.
combined_npvs <- rbindlist(lapply(names(npv_results), function(fuel) {
  base_fuel <- sub("_.*$", "", fuel)
  # 35. We label gas turbines separately from combined-cycle gas plants.
  base_fuel <- ifelse(base_fuel == "Gas", "Gas_CT", base_fuel)

  data.table(
    npv_results[[fuel]],
    Cost_Type = "FOM",
    Fuel = base_fuel
  )
}), fill = TRUE)

# 36. We group the remaining plants by retirement schedule.
pathway_expansion <- list(
  "A_D" = c("A", "D"),
  "B_C" = c("B1", "B2", "B3", "C1", "C2", "C3")
)

# 37. We assign fixed O&M to each pathway in the group.
expanded_combined_npvs <- combined_npvs[, .(
  Pathway = unlist(pathway_expansion[Pathway]),
  Scenario,
  NPV,
  Cost_Type,
  Fuel
), by = .(rowid = .I)]

expanded_combined_npvs[, I := NULL]

# 38. We combine all fuel groups.
combined_npvs_all <- rbind(expanded_gas_CC_npv, expanded_combined_npvs)

combined_npvs_summary <- combined_npvs_all[NPV != 0, .(
  mean_NPV = mean(NPV, na.rm = TRUE)/1e9,
  sd_NPV = sd(NPV, na.rm = TRUE)/1e9
), by = .(Pathway, Cost_Type, Fuel)]

# 39. We save the discounted costs for Module 13.
write.csv(combined_npvs_all, file = "__PROJECT_ROOT__/3 Total Costs/9 Total Costs Results/CAPEX_Fixed_Fossil.csv", row.names = FALSE)
