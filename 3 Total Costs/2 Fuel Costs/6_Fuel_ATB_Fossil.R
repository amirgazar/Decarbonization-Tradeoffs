# 1. We load the packages for fossil fuel costs.
library(data.table)
library(readxl)
library(dplyr)
library(stringr)

# 2. We discount annual costs to the base year.
calculate_npv <- function(dt, rate, base_year, col) {
  npv <- sum(dt[[col]] / (1 + rate)^(dt[["Year"]] - base_year))
  return(npv)
}

discount_rate <- 0.025
base_year <- 2024
new_england_states <- c("CT", "ME", "MA", "NH", "RI", "VT")

# 3. We use the cached CPI series supplied by the cost runner.
cpi_data <- fredr(series_id = "CPIAUCSL", observation_start = as.Date("2000-01-01"), observation_end = as.Date("2024-01-01"))

# 4. We obtain the 2018 and January 2024 price indices.
cpi_2018 <- filter(cpi_data, year(date) == 2018) %>% summarise(YearlyAvg = mean(value))
cpi_2024 <- filter(cpi_data, year(date) == 2024) %>% summarise(YearlyAvg = mean(value))

# 5. We convert the coal and gas rates from 2018 dollars to January 2024 dollars.
conversion_rate <- cpi_2024$YearlyAvg / cpi_2018$YearlyAvg

# 6. We read the ATB fuel cost workbook.
file_path <- "__PROJECT_ROOT__/4 External Data/NREL ATB/ATB_2021_Fuel_Costs_Fossil.xlsx"
sheet_names <- excel_sheets(file_path)
# 7. We read each sheet separately.
all_sheets <- lapply(sheet_names, function(sheet) read_excel(file_path, sheet = sheet))
names(all_sheets) <- sheet_names

# 8. We combine the sheets and adjust the annual rates for inflation.
ATB_2021 <- as.data.table(do.call(rbind, all_sheets))
ATB_2024 <- ATB_2021 %>%
  mutate(across(-1, ~ . * conversion_rate))

# 9. We keep one row per technology and year.
ATB_2024 <- melt(
  ATB_2024,
  id.vars = "Fuel Costs ($/MWh)",
  variable.name = "Year",
  value.name = "Cost_USD_per_MWh"
)
setnames(ATB_2024, "Fuel Costs ($/MWh)", "Technology")

# 10. We match each ATB technology to its fuel category.
ATB_2024 <- ATB_2024 %>%
  mutate(Fuel_Category = case_when(
    grepl("^Dedicated - ", Technology) ~ "Wood",
    grepl("^Coal-IGCC-AvgCF-", Technology) ~ "Coal",
    grepl("^Gas-CC-AvgCF - ", Technology) ~ "Gas_CC",
    grepl("^Gas-CT-AvgCF - ", Technology) ~ "Gas_CT"
  )) %>%
  filter(!is.na(Fuel_Category))

ATB_2024 <- ATB_2024 %>%
  distinct(Year, Fuel_Category, Cost_USD_per_MWh, .keep_all = TRUE)
setDT(ATB_2024)
ATB_2024[, Year := as.character(Year)]

# 11. We use the same January 2024 dedicated biopower fuel rate as Module 7.
wood <- fread("__PROJECT_ROOT__/4 External Data/NREL ATB/ATBe_2024.csv")[
  technology == "Biopower" & techdetail == "Dedicated" & core_metric_parameter == "Fuel" &
  core_metric_case == "Market" & crpyears == 30 & core_metric_variable %in% 2025:2050,
  .(Year = as.character(core_metric_variable), value)]
wood <- unique(wood)
stopifnot(nrow(wood) == 26L, !anyDuplicated(wood$Year), all(is.finite(wood$value)))
ATB_2024[Fuel_Category == "Wood", Cost_USD_per_MWh := wood$value[match(Year, wood$Year)]]

# 12. We read annual generation and heat input.
file_path_1 <- "__PROJECT_ROOT__/2 Generation Expansion Model/5 Dispatch Curve/4 Final Results/1 Comprehensive Days Summary Results/Yearly_Facility_Level_Results.csv"
file_path_2 <- "__PROJECT_ROOT__/2 Generation Expansion Model/5 Dispatch Curve/4 Final Results/1 Comprehensive Days Summary Results/Yearly_Results.csv"
output_path <- "__PROJECT_ROOT__/3 Total Costs/9 Total Costs Results"

facility_columns <- c("Facility_Unit.ID", "Year", "Simulation", "Pathway", "total_generation_GWh", "total_HI_mmBtu")
Facility_Level_Results <- as.data.table(fread(file_path_1, select = facility_columns))
Facility_Level_Results <- Facility_Level_Results[Pathway %in% c("A", "D", "B1", "B2", "B3", "C1", "C2", "C3")]

Yearly_Results <- as.data.table(fread(file_path_2))

# 13. We read existing and new plant data.
file_path <- "__PROJECT_ROOT__/2 Generation Expansion Model/2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/1 Fossil Fuels Facilities Data/Fossil_Fuel_Facilities_Data.csv"
Fossil_Fuels_NPC <- fread(file_path)
file_path <-"__PROJECT_ROOT__/2 Generation Expansion Model/2 Generation/2 Fossil Generation/2 New Fossil Fuels/1 New Fossil Fuels Facilities Data/New_Fossil_Fuel_Facilities_Data.csv"
Fossil_Fuels_NPC_new <- fread(file_path)
Fossil_Fuels_NPC_new <- Fossil_Fuels_NPC_new[1,]

# 14. We identify the fuel category for each unit.
Facilities_Data <- Fossil_Fuels_NPC %>%
  mutate(Fuel_Category = case_when(
    grepl("oil", Primary_Fuel_Type, ignore.case = TRUE) ~ "Oil",
    Primary_Fuel_Type == "Wood" ~ "Wood",
    Primary_Fuel_Type == "Coal" ~ "Coal",
    Primary_Fuel_Type == "Pipeline Natural Gas" & Unit_Type == "Combined cycle" ~ "Gas_CC",
    Primary_Fuel_Type == "Pipeline Natural Gas" & Unit_Type != "Combined cycle" ~ "Gas_CT",
    TRUE ~ "Gas_CT"
  ))

# 15. We attach each unit’s fuel category to its annual record.
Facility_Level_Results <- merge(Facility_Level_Results, Facilities_Data[, .(Facility_Unit.ID, Fuel_Category)], by = "Facility_Unit.ID", all.x = TRUE)

# 16. We use the same year format in both tables.
Facility_Level_Results[, Year := as.character(Year)]

# 17. We match the fuel cost per MWh by year and fuel.
Facility_Level_Results <- merge(Facility_Level_Results, ATB_2024[, .(Fuel_Category, Year, Cost_USD_per_MWh)],
           by = c("Fuel_Category", "Year"), all.x = TRUE)

# 18. We convert GWh to MWh for fuels priced per MWh.
Facility_Level_Results[, Total_Cost_USD := total_generation_GWh * Cost_USD_per_MWh * 1000]

# 19. We use one oil price per simulation across years, pathways and discount rates.
# 20. We use Calder et al. (2022), Table S5, for the cost per GJ of heat input.
# 21. We convert MMBtu to GJ once and apply the January 2024 USD price.
oil_prices <- data.table(Simulation = sort(unique(Yearly_Results$Simulation)))
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
oil_prices[, U := vapply(paste(20260906L, Simulation, "Fossil:Oil", "Fuel", sep = "|"), function(key) {
  set.seed(strtoi(substr(digest::digest(key, algo = "sha256", serialize = FALSE), 1, 7), 16L))
  runif(1)
}, numeric(1))]
oil_prices[, Price_USD_GJ := 13.70 + U * (17.36 - 13.70)]
fwrite(oil_prices, file.path(output_path, "Fuel_Oil_draws.csv"))
Facility_Level_Results[Fuel_Category == "Oil",
  Total_Cost_USD := total_HI_mmBtu * 1.05505585262 * oil_prices$Price_USD_GJ[match(Simulation, oil_prices$Simulation)]]
stopifnot(all(is.finite(Facility_Level_Results$Total_Cost_USD)))

# 22. We sum annual fuel costs and generation by fuel, simulation and pathway.
Facility_Level_Results <- Facility_Level_Results[, .(
  total_Fuel_costs_USD = sum(Total_Cost_USD, na.rm = TRUE),
  total_Fuel_used_MWh = sum(total_generation_GWh, na.rm = TRUE) * 1000
), by = .(Year, Simulation, Pathway, Fuel_Category)]

Facility_Level_Results_sim <- copy(Facility_Level_Results)
Facility_Level_Results$Year <- as.numeric(as.character(Facility_Level_Results$Year))

Facility_Level_Results <- Facility_Level_Results[, .(
  total_Fuel_costs_USD_mean = mean(total_Fuel_costs_USD, na.rm = TRUE),
  total_Fuel_costs_USD_max = max(total_Fuel_costs_USD, na.rm = TRUE),
  total_Fuel_costs_USD_min = min(total_Fuel_costs_USD, na.rm = TRUE)
), by = .(Year, Pathway, Fuel_Category)]

# 23. We price generation from new gas plants in MWh.
Fossil_new_gen <- Yearly_Results[, .(Year, Simulation, Pathway, Fuel_Category = as.character("Gas_CC"), total_generation_GWh = New_Fossil_Fuel_TWh * 1e3)]
ATB_2024[, Year := as.integer(as.character(Year))]
Fossil_new_gen <- merge(Fossil_new_gen,
                        ATB_2024[, .(Fuel_Category, Year, Cost_USD_per_MWh)],
                        by = c("Fuel_Category", "Year"), all.x = TRUE)

Fossil_new_gen[, Total_Cost_USD := total_generation_GWh * Cost_USD_per_MWh * 1000]
Fossil_new_gen <- Fossil_new_gen[, .(
  total_Fuel_costs_USD = sum(Total_Cost_USD, na.rm = TRUE),
  total_Fuel_used_MWh = sum(total_generation_GWh, na.rm = TRUE) * 1000
), by = .(Year, Simulation, Pathway, Fuel_Category)]
Fossil_new_gen_sim <- copy(Fossil_new_gen)

Fossil_new_gen <- Fossil_new_gen[, .(
  total_Fuel_costs_USD_mean = mean(total_Fuel_costs_USD, na.rm = TRUE),
  total_Fuel_costs_USD_max = max(total_Fuel_costs_USD, na.rm = TRUE),
  total_Fuel_costs_USD_min = min(total_Fuel_costs_USD, na.rm = TRUE)
), by = .(Year, Pathway, Fuel_Category)]

# 24. We combine existing and new plant costs.
Facility_Level_Results <- rbind(Facility_Level_Results, Fossil_new_gen)
Facility_Level_Results <- Facility_Level_Results[, .(
  total_Fuel_costs_USD_mean = sum(total_Fuel_costs_USD_mean, na.rm = TRUE),
  total_Fuel_costs_USD_max = sum(total_Fuel_costs_USD_max, na.rm = TRUE),
  total_Fuel_costs_USD_min = sum(total_Fuel_costs_USD_min, na.rm = TRUE)
), by = .(Year, Pathway, Fuel_Category)]

# 25. We discount fuel costs for each pathway.
pathways <- unique(Facility_Level_Results$Pathway)
fossil_fuels <- unique(Facility_Level_Results$Fuel_Category)
npv_results_fossil <- list()

for (path in pathways) {
  for (fossil_info in fossil_fuels) {
    fossil_data <- Facility_Level_Results[Pathway == path & Fuel_Category == fossil_info]
    result <- calculate_npv(fossil_data, discount_rate, base_year, "total_Fuel_costs_USD_mean")
    npv_results_fossil[[paste0(path, "_", fossil_info, "_fuel_NPV_")]] <- result
  }
}

# 26. We combine the discounted fuel costs.
combined_npvs_fuel <- rbindlist(lapply(names(npv_results_fossil), function(name) {
  parts <- strsplit(name, "_")[[1]]
  # 27. We preserve both parts of each gas technology name.
  data.table(Pathway = parts[1], NPV = npv_results_fossil[[name]], Technology = if (parts[2] == "Gas") paste(parts[2], parts[3], sep = "_") else parts[2])
}), fill = TRUE)

combined_npvs_fuel <- combined_npvs_fuel[NPV != 0,]
combined_npvs_summary_1 <- combined_npvs_fuel[, .(
  sum_NPV = sum(NPV, na.rm = TRUE)/1e9
), by = .(Pathway)]

# 28. We save the fuel cost summary.
write.csv(combined_npvs_fuel, file = file.path(output_path, "Fuel_Fossil.csv"), row.names = FALSE)

# 29. We retain the cost for each simulation for use in Module 13.
Facility_Level_Results_sim <- rbind(Facility_Level_Results_sim, Fossil_new_gen_sim)
Facility_Level_Results_sim$Year <- as.numeric(as.character(Facility_Level_Results_sim$Year))
npv_per_sim <- Facility_Level_Results_sim[, .(
  NPV = calculate_npv(.SD, discount_rate, base_year, "total_Fuel_costs_USD")
), by = .(Simulation, Pathway, Fuel_Category)]

npv_per_sim <- npv_per_sim[NPV != 0,]
npv_per_sim <- npv_per_sim[, .(
  sum_NPV = sum(NPV, na.rm = TRUE)/1e9
), by = .(Pathway, Simulation)]
combined_npvs_summary_2 <- npv_per_sim[, .(
  mean_NPV = mean(sum_NPV, na.rm = TRUE),
  sd_NPV = sd(sum_NPV, na.rm = TRUE)
), by = .(Pathway)]

write.csv(
  npv_per_sim,
  file.path(output_path, "Fuel_Fossil_per_Simulation.csv"),
  row.names = FALSE
)

