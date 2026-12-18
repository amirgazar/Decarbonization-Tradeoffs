if (!isTRUE(getOption("phased.cost_runner", FALSE))) stop("Start with 1 Run costs.R.")
# 1. We load the packages for the annual air pollution calculations.
library(data.table)
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)

# 2. We discount each year’s damages to the base year.
calculate_npv <- function(dt, rate, base_year, col) {
  npv <- sum(dt[[col]] / (1 + rate)^(dt[["Year"]] - base_year))
  return(npv)
}

discount_rate <- 0.025
base_year <- 2024

lbs_tons_conversion<- 1 / 2204.62  # We convert pounds to metric tonnes.
ton_conversion <- 0.907185  # We convert short tons to metric tonnes.

# 3. We use the annual results for existing units and new gas generation.
file_path_1 <- "__PROJECT_ROOT__/2 Generation Expansion Model/5 Dispatch Curve/4 Final Results/1 Comprehensive Days Summary Results/Yearly_Facility_Level_Results_County_added_in.csv"
file_path_2 <- "__PROJECT_ROOT__/2 Generation Expansion Model/5 Dispatch Curve/4 Final Results/1 Comprehensive Days Summary Results/Yearly_Results.csv"
output_path <- "__PROJECT_ROOT__/3 Total Costs/9 Total Costs Results"

# 4. We look up county and emission rates once for each generating unit.
facility_activity <- fread(file_path_1)
Facility_Level_Results <- unique(facility_activity, by = "Facility_Unit.ID")
Facility_Level_Results <- Facility_Level_Results[Pathway %in% c("A", "D", "B1", "B2", "B3", "C1", "C2", "C3")]

Yearly_Results <- fread(file_path_2, select = c("Simulation", "Year", "Pathway", "New_Fossil_Fuel_TWh"))

# 5. We read the existing fleet and the proposed gas plants.
file_path <- "__PROJECT_ROOT__/2 Generation Expansion Model/2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/1 Fossil Fuels Facilities Data/Fossil_Fuel_Facilities_Data.csv"
Facilities_Data <- fread(file_path)
file_path <-"__PROJECT_ROOT__/2 Generation Expansion Model/2 Generation/2 Fossil Generation/2 New Fossil Fuels/1 New Fossil Fuels Facilities Data/New_Fossil_Fuel_Facilities_Data.csv"
Fossil_Fuels_NPC_new <- fread(file_path)
setkey(Fossil_Fuels_NPC_new, "Unit_ID")

cpi_data <- fredr(series_id = "CPIAUCSL", observation_start = as.Date("2000-01-01"), observation_end = as.Date("2024-01-01"))

# 6. We use the consumer price index to express the AP3 values in January 2024 dollars.
cpi_2000 <- filter(cpi_data, year(date) == 2000) %>% summarise(YearlyAvg = mean(value))
cpi_2024 <- filter(cpi_data, year(date) == 2024) %>% summarise(YearlyAvg = mean(value))

conversion_rate <- cpi_2024$YearlyAvg / cpi_2000$YearlyAvg

# 7. We match New England counties using the state digits in the numeric FIPS codes.
ne_fips <- c("90", "23", "25", "33", "44", "50")

# 8. We read the AP3 damage rates by stack height and convert short tons to metric tonnes.
path <- "__PROJECT_ROOT__/4 External Data/AP3 Model/air_emissions_below250.csv"
air_emissions_below250 <- as.data.frame(fread(file = path))
air_emissions_below250$fips <- as.character(air_emissions_below250$fips)
air_emissions_below250 <- air_emissions_below250 %>%
  filter(substr(fips, 1, 2) %in% ne_fips)

air_emissions_below250 <- air_emissions_below250 %>%
  select(-County) %>%
  mutate(across(NH3:PM10, ~ (.x * conversion_rate / ton_conversion)))

path <- "__PROJECT_ROOT__/4 External Data/AP3 Model/air_emissions_above500.csv"
air_emissions_above500 <- as.data.frame(fread(file = path))
air_emissions_above500$fips <- as.character(air_emissions_above500$fips)
air_emissions_above500 <- air_emissions_above500 %>%
  filter(substr(fips, 1, 2) %in% ne_fips)
air_emissions_above500 <- air_emissions_above500 %>%
  mutate(across(NH3:PM10, ~ (.x * conversion_rate / ton_conversion)))

path <- "__PROJECT_ROOT__/4 External Data/AP3 Model/air_emissions_above250_below500.csv"
air_emissions_between250_500 <- as.data.frame(fread(file = path))
air_emissions_between250_500$fips <- as.character(air_emissions_between250_500$fips)
air_emissions_between250_500 <- air_emissions_between250_500 %>%
  filter(substr(fips, 1, 2) %in% ne_fips)
air_emissions_between250_500 <- air_emissions_between250_500 %>%
  select(-County) %>%
  mutate(across(NH3:PM10, ~ (.x * conversion_rate / ton_conversion)))

# 9. We match New England plants to stack heights from EIA-860.
new_england_states <- c("CT", "ME", "MA", "NH", "RI", "VT")
file_path <- "__PROJECT_ROOT__/4 External Data/U.S. EIA 860/eia8602023/6_2_EnviroEquip_Y2023.xlsx"
sheet_name <- "Stack Flue"
eia_860_2023_stack <- read_excel(file_path, sheet = sheet_name, skip = 1)
eia_860_2023_stack<- eia_860_2023_stack[eia_860_2023_stack$State %in% new_england_states, ]
setDT(eia_860_2023_stack)

Facilities_Data_updated <- eia_860_2023_stack[Facilities_Data,
                                              on = c("Plant Code" = "Facility_ID"),
                                              .(Facility_ID = Facility_ID, Unit_ID = Unit_ID, Stack_Height_ft = `Stack Height (Feet)`),
                                              nomatch = 0L]

Facilities_Data_updated <- Facilities_Data_updated[, .SD[1], by = Facility_ID]

Facilities_Data <- merge(Facilities_Data, Facilities_Data_updated, by = "Facility_ID", all.x = TRUE)

# 10. We fill missing stack heights from the reviewed unit list.
manual_matches <- data.frame(
  Stack_Height_ft = c(210, 320, 320, 320, 425, 500, 305, 305, 305, 305, 498, 498, 498, 500, 223, 187, 187, 445, 445, 226, 227, 226, 269, 362, 340, 340, 249, 390, 185, 185, 255, 255, 150, 150, 150, 150, 266, 266, 498, 215, 215, 298, 251, 498),
  Facility_Unit.ID = c("10726_1", "1507_1", "1507_2", "1507_3", "1507_4", "1588_7", "1588_81", "1588_82", "1588_93", "1588_94", "1599_1", "1599_2", "1599_3", "1626_4", "1642_3", "1682_8", "1682_9", "2364_1", "2364_2", "2367_4", "2367_5", "2367_6", "50243_6", "50243_7", "544_7", "544_8", "546_5", "546_6", "55107_1", "55107_2", "55317_11", "55317_12", "55661_1", "55661_2", "56047_1", "56047_2", "562_2", "562_3", "562_4", "56798_1", "56798_2", "568_501", "568_2", "568_3")
)
# 11. We use unit-specific damage rates for these tall stacks.
additional_matches <- data.frame(
  Stack_Height_ft = rep(600, 23),
  Facility_Unit.ID = c(
    "1507_1", "1507_2", "1507_3", "1507_4",
    "1599_1", "1599_2", "1599_3",
    "1619_1", "1619_2", "1619_3", "1619_4",
    "1626_1", "1626_2", "1626_3", "1626_4",
    "1588_7", "1588_81", "1588_82", "1588_93", "1588_94", "1588_MJ-1",
    "55661_1", "55661_2"),
  NH3 = c(422, 422, 422, 422, 1192, 1192, 1192, 2970, 2970, 2970, 2970, 2360, 2360, 2360, 2360, 3256, 3256, 3256, 3256, 3256, 3256, 790, 790),
  PM2.5 = c(467, 467, 467, 467, 1153, 1153, 1153, 2100, 2100, 2100, 2100, 1791, 1791, 1791, 1791, 2345, 2345, 2345, 2345, 2345, 2345, 725, 725),
  NOx = c(94, 94, 94, 94, 103, 103, 103, 114, 114, 114, 114, 109, 109, 109, 109, 112, 112, 112, 112, 112, 112, 98, 98),
  SO2 = c(406, 406, 406, 406, 738, 738, 738, 972, 972, 972, 972, 960, 960, 960, 960, 1142, 1142, 1142, 1142, 1142, 1142, 484, 484),
  VOC = c(115, 115, 115, 115, 190, 190, 190, 294, 294, 294, 294, 260, 260, 260, 260, 321, 321, 321, 321, 321, 321, 144, 144),
  PM10 = c(71, 71, 71, 71, 171, 171, 171, 317, 317, 317, 317, 274, 274, 274, 274, 362, 362, 362, 362, 362, 362, 109, 109)
)

# 12. We convert the tall-stack rates to the same dollar year and mass units.
additional_matches <- additional_matches %>% mutate(across(NH3:PM10, ~ .x * conversion_rate / ton_conversion))
# 13. We give the tall-stack list priority when a unit appears on both lists.
combined_matches <- bind_rows(additional_matches, manual_matches) %>%
  distinct(Facility_Unit.ID, .keep_all = TRUE)

Facilities_Data <- Facilities_Data %>%
  left_join(combined_matches, by = c("Facility_Unit.ID" = "Facility_Unit.ID")) %>%
  mutate(Stack_Height_ft = coalesce(Stack_Height_ft.x, Stack_Height_ft.y)) %>%
  select(-Stack_Height_ft.x, -Stack_Height_ft.y)

# 14. We assign 120 feet when neither source reports a stack height.
selected_facilities_data <- Facilities_Data[, .(Facility_Unit.ID, Stack_Height_ft)]
selected_facilities_data[is.na(Stack_Height_ft), Stack_Height_ft := 120]
Facility_Level_Results <- selected_facilities_data[Facility_Level_Results, on = .(Facility_Unit.ID)]

# 15. We use numeric county codes to match the AP3 tables.
Facility_Level_Results$GEOID <- as.integer(Facility_Level_Results$GEOID)
air_emissions_below250$fips <- as.integer(air_emissions_below250$fips)
air_emissions_between250_500$fips <- as.integer(air_emissions_between250_500$fips)

# 16. We use physical stack height as a proxy for effective release height in AP3.
# We convert feet to meters before applying the AP3 height categories.
Facility_Level_Results[, Stack_Height_m := Stack_Height_ft * 0.3048]
stopifnot(all(is.finite(Facility_Level_Results$Stack_Height_m)), all(Facility_Level_Results$Stack_Height_m >= 0))
facilities_below_250 <- Facility_Level_Results[Stack_Height_m < 250]
facilities_between_250_500 <- Facility_Level_Results[Stack_Height_m >= 250 & Stack_Height_m <= 500]
facilities_above_500 <- Facility_Level_Results[Stack_Height_m > 500]

# 17. We match the two lower groups by county and the tallest stacks by unit.
facilities_below_250 <- left_join(facilities_below_250, air_emissions_below250, by = c("GEOID" = "fips"))
facilities_between_250_500 <- left_join(facilities_between_250_500, air_emissions_between250_500, by = c("GEOID" = "fips"))
facilities_above_500 <- left_join(facilities_above_500, additional_matches, by = "Facility_Unit.ID")

create_empty_dt <- function(template) {
  empty_dt <- template[0]
  return(empty_dt)
}

# 18. We preserve the column names when a height group is empty.
if (nrow(facilities_below_250) == 0) {
  facilities_below_250 <- create_empty_dt(Facility_Level_Results)
}
if (nrow(facilities_between_250_500) == 0) {
  facilities_between_250_500 <- create_empty_dt(Facility_Level_Results)
}
if (nrow(facilities_above_500) == 0) {
  facilities_above_500 <- create_empty_dt(Facility_Level_Results)
}

Facility_Level_Results <- rbindlist(list(facilities_below_250, facilities_between_250_500, facilities_above_500), use.names = TRUE, fill = TRUE)

# 19. We check the NOx rates before and after we combine the height groups.
print(summary(facilities_below_250$NOx))
print(summary(facilities_between_250_500$NOx))
print(summary(facilities_above_500$NOx))

print(summary(Facility_Level_Results$NOx))

# 20. We convert the published carbon monoxide damage range from 2019 to January 2024 dollars.
co_cost_min_2019 <- 2
co_cost_max_2019 <- 1982

cpi_2019 <- filter(cpi_data, year(date) == 2019) %>% summarise(YearlyAvg = mean(value))

conversion_rate <- cpi_2024$YearlyAvg / cpi_2019$YearlyAvg

co_cost_min_2024 <- co_cost_min_2019 * conversion_rate
co_cost_max_2024 <- co_cost_max_2019 * conversion_rate

# 21. We stop if a unit lacks an AP3 reference rate.
if (anyNA(Facility_Level_Results[,.(NOx,SO2,PM2.5,PM10,VOC)])) stop("Missing AP3 damage coefficients")
# 22. We use each unit’s relative SO2 damage rate to place its CO cost within the published range.
Facility_Level_Results[, SO2_ratio := SO2 / max(SO2, na.rm = TRUE)]

Facility_Level_Results[, CO := co_cost_min_2024 + (co_cost_max_2024 - co_cost_min_2024) * SO2_ratio]

# 23. We apply AP4 to NOx, SO2, fine particles and VOCs after we calculate CO costs.
# 24. We retain AP3 for coarse particles because the AP4 tables lack that rate.
air_model <- getOption("phased.air_model","AP4_hybrid")
Facility_Level_Results <- apply_ap4(Facility_Level_Results,review_root,output_path,cpi_data,air_model)
AP4_VSL <- attr(Facility_Level_Results,"AP4_VSL")

# 25. We read the plant-level particulate matter (PM) rates from EIA-923.
file_path <- "__PROJECT_ROOT__/4 External Data/U.S. EIA 923/f923_2023/EIA923_Schedule_8_Annual_Envir_Infor_2023_Final.xlsx"
sheet_name <- "8C Air Emissions Control Info"
EPA_f923_2023 <- read_excel(file_path, sheet = sheet_name, skip = 4)
setDT(EPA_f923_2023)
# 26. We use the national unit inventory to calculate fallback rates by fuel and technology.
file_path <- "__PROJECT_ROOT__/4 External Data/U.S. EPA CAMPD/States Historical and Simulated Data/USA/Facilities_Data_USA.csv"
Fossil_Fuels_NPC_USA <- fread(file_path)

# 27. We use the annual PM rate reported in EIA-923, Schedule 8C, in lb/MMBtu.
# 28. We keep valid rates even when the plant reports no removal efficiency.
selected_cols <- EPA_f923_2023[, .(Facility_ID = `Plant ID`, PM_lbs_mmBTU = `PM Emissions Rate \r\n(lbs/MMBtu)`)]
selected_cols$PM_lbs_mmBTU <- as.numeric(selected_cols$PM_lbs_mmBTU)
selected_cols <- selected_cols[
  is.finite(PM_lbs_mmBTU) & PM_lbs_mmBTU >= 0,
  .(Facility_ID, PM_lbs_mmBTU)
]
# 29. We average the valid rates at each plant before we match them to generating units.
selected_cols <- selected_cols[, .(PM_lbs_mmBTU = mean(PM_lbs_mmBTU, na.rm = TRUE)), by = Facility_ID]

Air_Pollutant_Fuels_NPC_USA <- selected_cols[Fossil_Fuels_NPC_USA, on = .(Facility_ID), allow.cartesian = TRUE]
Air_Pollutant_Fuels_NPC_USA[, Fuel_Category := fcase(
  grepl("oil", Primary_Fuel_Type, ignore.case = TRUE), "Oil",
  grepl("coal", Primary_Fuel_Type, ignore.case = TRUE), "Coal",
  grepl("wood", Primary_Fuel_Type, ignore.case = TRUE), "Wood",
  grepl("gas", Primary_Fuel_Type, ignore.case = TRUE) & grepl("Combustion Turbine", Unit_Type, ignore.case = TRUE), "Gas_CT",
  grepl("gas", Primary_Fuel_Type, ignore.case = TRUE), "Gas_CC",
  default = "Other"
)]
mean_ratios_USA <- Air_Pollutant_Fuels_NPC_USA[, .(
  mean_PM_lbs_mmBTU = mean(PM_lbs_mmBTU, na.rm = TRUE)
), by = Fuel_Category]

# 30. We identify the plants in the New England fleet.
Facility_ID_NE <- unique(Facilities_Data$Facility_ID)
EPA_f923_2023 <- EPA_f923_2023[`Plant ID` %in% Facility_ID_NE]

# 31. We group the regional fleet using the same definitions as the national inventory.
Facilities_Data[, Fuel_Category := fcase(
  grepl("oil", Primary_Fuel_Type, ignore.case = TRUE), "Oil",
  grepl("coal", Primary_Fuel_Type, ignore.case = TRUE), "Coal",
  grepl("wood", Primary_Fuel_Type, ignore.case = TRUE), "Wood",
  grepl("gas", Primary_Fuel_Type, ignore.case = TRUE) & grepl("Combustion Turbine", Unit_Type, ignore.case = TRUE), "Gas_CT",
  grepl("gas", Primary_Fuel_Type, ignore.case = TRUE), "Gas_CC",
  default = "Other"
)]

Air_Pollutant_Fuels_NPC <- selected_cols[Facilities_Data, on = .(Facility_ID), allow.cartesian = TRUE]

mean_ratios <- Air_Pollutant_Fuels_NPC[, .(
  mean_PM_lbs_mmBTU = mean(PM_lbs_mmBTU, na.rm = TRUE)
), by = Fuel_Category]

# 32. We fill missing plant rates with the regional mean for the same category.
Air_Pollutant_Fuels_NPC <- merge(Air_Pollutant_Fuels_NPC, mean_ratios, by = "Fuel_Category", all.x = TRUE)

Air_Pollutant_Fuels_NPC[is.na(PM_lbs_mmBTU), PM_lbs_mmBTU := mean_PM_lbs_mmBTU]

# 33. We use the national mean for that category if the regional mean is missing.
Air_Pollutant_Fuels_NPC[is.na(PM_lbs_mmBTU), PM_lbs_mmBTU :=
  mean_ratios_USA$mean_PM_lbs_mmBTU[match(Fuel_Category, mean_ratios_USA$Fuel_Category)]]

Air_Pollutant_Fuels_NPC[, c("mean_PM_lbs_mmBTU") := NULL]

# 34. We attach plant rates to the units in the dispatch results.
selected_cols <- Air_Pollutant_Fuels_NPC[, .(Facility_Unit.ID, Facility_ID, Unit_ID.x, Primary_Fuel_Type, Facility_Name,PM_lbs_mmBTU, mean_NOx_lbs_MW,
                                             mean_SO2_lbs_MW, mean_HI_mmBtu_per_MW = mean_Heat_Input_mmBtu/Estimated_NameplateCapacity_MW, mean_NOx_lbs_MW_estimate,
                                             mean_SO2_lbs_MW_estimate, mean_HI_mmBtu_per_MW_estimate = mean_HI_mmBtu_per_MW)]
Facility_Level_Results <- selected_cols[Facility_Level_Results, on = "Facility_Unit.ID"]

Facility_Level_Results_unique <- unique(Facility_Level_Results, by = "Facility_Unit.ID")
fwrite(Facility_Level_Results_unique, file = file.path(output_path, "Facility_Level_airpollutant_costs.csv"), row.names = FALSE)

# 35. We process unit records in blocks to limit memory use.
rate_columns <- c("Facility_Unit.ID", setdiff(names(Facility_Level_Results_unique), names(facility_activity)))
unit_rates <- Facility_Level_Results_unique[, ..rate_columns]
cost_columns <- c("total_NOx_USD", "total_SO2_USD", "total_PM2.5_USD", "total_PM_coarse_USD", "total_CO_USD", "total_VOC_USD")
compact_air <- Sys.getenv("PHASED_COMPACT_AIR") == "1"
existing_costs <- list()
for (first_row in seq.int(1L, nrow(facility_activity), by = 250000L)) {
  last_row <- min(first_row + 249999L, nrow(facility_activity))
  Facility_Level_Results <- unit_rates[facility_activity[first_row:last_row], on = "Facility_Unit.ID"]

# 36. We use generation and unit rates to fill gaps in NOx, SO2 and heat input.
Facility_Level_Results[
  is.na(total_NOx_lbs),
  total_NOx_lbs := total_generation_GWh * 1e3 * mean_NOx_lbs_MW_estimate
]

Facility_Level_Results[
  is.na(total_SO2_lbs),
  total_SO2_lbs := total_generation_GWh * 1e3 * mean_SO2_lbs_MW_estimate
]

Facility_Level_Results[
  is.na(total_HI_mmBtu),
  total_HI_mmBtu := total_generation_GWh * 1e3 * mean_HI_mmBtu_per_MW_estimate
]

# 37. We multiply heat input by the reported or estimated PM rate and convert pounds to metric tonnes.
Facility_Level_Results[, PM_total_tonnes := total_HI_mmBtu * PM_lbs_mmBTU * lbs_tons_conversion]

# 38. We approximate PM10 by total PM and subtract PM2.5 to estimate coarse PM (PM10–2.5).
Facility_Level_Results[, PM2.5_tonnes := fcase(
  grepl("oil", Fuel_type_1, ignore.case = TRUE), PM_total_tonnes * 69/100,
  grepl("coal", Fuel_type_1, ignore.case = TRUE), PM_total_tonnes * 32.5/100,
  grepl("wood", Fuel_type_1, ignore.case = TRUE), PM_total_tonnes,
  grepl("gas", Fuel_type_1, ignore.case = TRUE), PM_total_tonnes
)]

# We use the AP3 field PM10 only to value the coarse fraction.
Facility_Level_Results[, PM_coarse_tonnes := PM_total_tonnes - PM2.5_tonnes]

# 39. We convert reported NOx and SO2 from pounds to metric tonnes.
Facility_Level_Results[, total_NOx_tons := total_NOx_lbs * lbs_tons_conversion]
Facility_Level_Results[, total_SO2_tons := total_SO2_lbs * lbs_tons_conversion]

# 40. We use the EPA AP-42 carbon monoxide factors for each fuel.
Facility_Level_Results[, CO_tons := fcase(
  grepl("oil", Fuel_type_1, ignore.case = TRUE), total_HI_mmBtu * (5/150) * lbs_tons_conversion,
  grepl("coal", Fuel_type_1, ignore.case = TRUE), total_HI_mmBtu * (0.5/26) * lbs_tons_conversion,
  grepl("wood", Fuel_type_1, ignore.case = TRUE), total_HI_mmBtu * 0.6 * lbs_tons_conversion,
  grepl("gas", Fuel_type_1, ignore.case = TRUE), total_HI_mmBtu * 3.0e-02 * lbs_tons_conversion
)]

# 41. We estimate VOCs as 35% of PM for oil and 20% for coal. We use heat input for wood and gas.
Facility_Level_Results[, VOC_tons := fcase(
  grepl("oil", Fuel_type_1, ignore.case = TRUE), PM_total_tonnes * 0.35,
  grepl("coal", Fuel_type_1, ignore.case = TRUE), PM_total_tonnes * 0.2,
  grepl("wood", Fuel_type_1, ignore.case = TRUE), total_HI_mmBtu * 0.017 * lbs_tons_conversion,
  grepl("gas", Fuel_type_1, ignore.case = TRUE), total_HI_mmBtu * 2.1e-03 * lbs_tons_conversion
)]

# 42. We multiply each pollutant mass by the corresponding damage per metric tonne.
Facility_Level_Results[, total_NOx_USD := total_NOx_tons * NOx]
Facility_Level_Results[, total_SO2_USD := total_SO2_tons * SO2]
Facility_Level_Results[, total_PM2.5_USD := PM2.5_tonnes * PM2.5]
Facility_Level_Results[, total_PM_coarse_USD := PM_coarse_tonnes * PM10]
Facility_Level_Results[, total_VOC_USD := VOC_tons * VOC]
Facility_Level_Results[, total_CO_USD := CO_tons * CO]

  # 43. We keep the row identifiers and six damage values when we use compact output.
  export_columns <- if (compact_air) c("Facility_Unit.ID", "Simulation", "Pathway", "Year", "County", "State", cost_columns) else names(Facility_Level_Results)
  fwrite(Facility_Level_Results[, ..export_columns], file = file.path(output_path, "Facility_Level_Results_Existing.csv"),
         row.names = FALSE, append = first_row > 1L)
  existing_costs[[length(existing_costs) + 1L]] <- Facility_Level_Results[, lapply(.SD, sum, na.rm = TRUE),
    by = .(Year, Simulation, Pathway, County, State), .SDcols = cost_columns]
}
rm(facility_activity)
Facility_Level_Results <- rbindlist(existing_costs)
rm(existing_costs)
gc()

# 44. We sum damages by year, simulation and pathway.
Yearly_Facility_Level_Results <- Facility_Level_Results[, .(
  total_NOx_USD = sum(total_NOx_USD, na.rm = TRUE),
  total_SO2_USD = sum(total_SO2_USD, na.rm = TRUE),
  total_PM2.5_USD = sum(total_PM2.5_USD, na.rm = TRUE),
  total_PM_coarse_USD = sum(total_PM_coarse_USD, na.rm = TRUE),
  total_CO_USD = sum(total_CO_USD, na.rm = TRUE),
  total_VOC_USD = sum(total_VOC_USD, na.rm = TRUE)
), by = .(Year, Simulation, Pathway)]

Yearly_Facility_Level_Results[, total_air_emission_USD := total_NOx_USD + total_SO2_USD + total_PM2.5_USD +
                                total_PM_coarse_USD + total_CO_USD + total_VOC_USD]

fwrite(Yearly_Facility_Level_Results, file = file.path(output_path, "Yearly_Facility_Level_Results_Existing.csv"), row.names = FALSE)

# 45. We calculate the present value of existing plant damages for each simulation and pathway.
process_Air_Pollutant <- function(sim, path, data) {
  filtered_data <- data[Simulation == sim & Pathway == path]
  npv <- calculate_npv(filtered_data, discount_rate, base_year, "total_air_emission_USD")
  return(npv)
}

simulations <- unique(Yearly_Facility_Level_Results$Simulation)
Pathways <- unique(Yearly_Facility_Level_Results$Pathway)
npv_results <- list()

for (sim in simulations) {
  for (path in Pathways) {
    npv <- process_Air_Pollutant(sim, path, Yearly_Facility_Level_Results)
    npv_results[[paste0(sim, "_", path, "_Total_Air_Pollutant_NPV")]] <- npv
  }
}

combined_npvs <- rbindlist(lapply(names(npv_results), function(name) {
  parts <- strsplit(name, "_")[[1]]
  data.table(Simulation = parts[1], Pathway = parts[2], NPV = npv_results[[name]])
}), fill = TRUE)
combined_npvs <- combined_npvs[NPV != 0]
fwrite(combined_npvs, file = file.path(output_path, "Air_Emissions_Existing.csv"), row.names = FALSE)

# 46. We plot annual damages in millions of dollars by pollutant and pathway.
Yearly_Facility_Level_Results_long <- melt(Yearly_Facility_Level_Results,
                                           id.vars = c("Year", "Simulation", "Pathway"),
                                           measure.vars = c("total_NOx_USD", "total_SO2_USD", "total_PM2.5_USD", "total_PM_coarse_USD", "total_CO_USD", "total_VOC_USD", "total_air_emission_USD"),
                                           variable.name = "Pollutant",
                                           value.name = "Value")
setDT(Yearly_Facility_Level_Results_long)
Yearly_Facility_Level_Results_long[, Value := Value / 1e6]

ggplot(Yearly_Facility_Level_Results_long, aes(x = Year, y = Value, color = Pathway)) +
  geom_line() +
  facet_wrap(~ Pollutant, scales = "free_y") +
  labs(title = "Temporal Evolution of Emissions by Pathway",
       x = "Year",
       y = "Emission Cost (mUSD)") +
  theme_minimal()

# 47. We convert the 2006 value of a statistical life to January 2024 dollars for the AP3 comparison.
mortality_million_USD_2006 <- 7.4

cpi_2006 <- filter(cpi_data, year(date) == 2006) %>% summarise(YearlyAvg = mean(value))

conversion_rate <- cpi_2024$YearlyAvg / cpi_2006$YearlyAvg

mortality_million_USD_2024 <- mortality_million_USD_2006 * conversion_rate

combined_npvs$NPV_millions <- combined_npvs$NPV /1e6
# 48. We use undiscounted annual AP4 damages for NOx, SO2, fine particles and VOCs to estimate mortality.
if(air_model!="AP3_pipeline") {
 mortality_by_case <- Yearly_Facility_Level_Results[,.(mortality=sum(total_NOx_USD+total_SO2_USD+total_PM2.5_USD+total_VOC_USD)/AP4_VSL),by=.(Simulation,Pathway)]
 combined_npvs[,Simulation:=as.integer(Simulation)]
 combined_npvs <- merge(combined_npvs,mortality_by_case,by=c("Simulation","Pathway"),all.x=TRUE)
} else combined_npvs$mortality <- combined_npvs$NPV_millions / mortality_million_USD_2024

# 49. We group annual damages by the county where each plant emits the pollutants.
Yearly_County_Level_Results <- Facility_Level_Results[, .(
  total_NOx_USD = sum(total_NOx_USD, na.rm = TRUE),
  total_SO2_USD = sum(total_SO2_USD, na.rm = TRUE),
  total_PM2.5_USD = sum(total_PM2.5_USD, na.rm = TRUE),
  total_PM_coarse_USD = sum(total_PM_coarse_USD, na.rm = TRUE),
  total_CO_USD = sum(total_CO_USD, na.rm = TRUE),
  total_VOC_USD = sum(total_VOC_USD, na.rm = TRUE)
), by = .(Year, Simulation, Pathway, County, State)]

Yearly_County_Level_Results[, total_air_emission_USD := total_NOx_USD + total_SO2_USD + total_PM2.5_USD +
                                total_PM_coarse_USD + total_CO_USD + total_VOC_USD]
Yearly_County_Level_Results[, mortality_annual_person := total_air_emission_USD/ mortality_million_USD_2024/ 1e6]
# 50. We exclude coarse particles and CO from the AP4 mortality estimate.
if(air_model!="AP3_pipeline") Yearly_County_Level_Results[,mortality_annual_person:=(total_NOx_USD+total_SO2_USD+total_PM2.5_USD+total_VOC_USD)/AP4_VSL]

# 51. We discount damages and sum mortality without discounting.
Yearly_County_Level_Results[, Year := as.numeric(as.character(Year))]

County_Level_NPV <- Yearly_County_Level_Results[, .(
  npv_NOx_USD = calculate_npv(.SD, discount_rate, base_year, "total_NOx_USD"),
  npv_SO2_USD = calculate_npv(.SD, discount_rate, base_year, "total_SO2_USD"),
  npv_PM2.5_USD = calculate_npv(.SD, discount_rate, base_year, "total_PM2.5_USD"),
  npv_PM_coarse_USD = calculate_npv(.SD, discount_rate, base_year, "total_PM_coarse_USD"),
  npv_CO_USD = calculate_npv(.SD, discount_rate, base_year, "total_CO_USD"),
  npv_VOC_USD = calculate_npv(.SD, discount_rate, base_year, "total_VOC_USD"),
  npv_total_air_emission_USD = calculate_npv(.SD, discount_rate, base_year, "total_air_emission_USD"),
  mortality_person = sum(mortality_annual_person)
), by = .(County, State, Simulation, Pathway)]

fwrite(County_Level_NPV, file = file.path(output_path, "Air_Emissions_County_Level_Existing.csv"), row.names = FALSE)

# 52. We prepare one record per new gas plant.
Fossil_Fuels_NPC_new[, Facility_Unit.ID := NULL]
Fossil_Fuels_NPC_new[, Year := year(Commercial_Operation_Date)]
Fossil_Fuels_NPC_new <- Fossil_Fuels_NPC_new[!duplicated(Facility_ID)]
columns_to_multiply <- c("Estimated_NameplateCapacity_MW", "mean_Heat_Input_mmBtu")
Fossil_Fuels_NPC_new[, (columns_to_multiply) := lapply(.SD, function(x) x * 2), .SDcols = columns_to_multiply]

# 53. We select the counties used for the new gas plant locations.
nh_counties <- c("Rockingham County", "Strafford County")
ct_counties <- c("Fairfield County", "Hartford County", "Middlesex County", "New Haven County", "New London County", "Windham County")
ri_counties <- c("Newport County", "Providence County", "Washington County")

# 54. We select existing combined-cycle gas units in these counties.
Facilities_Data_filtered <- Air_Pollutant_Fuels_NPC[
  Primary_Fuel_Type == "Pipeline Natural Gas" &
    Unit_Type == "Combined cycle" &
    (
      (State == "NH" & County %in% nh_counties) |
        (State == "CT" & County %in% ct_counties) |
        (State == "RI" & County %in% ri_counties)
    ),
]

set.seed(1)

# 55. We sample up to 18 units with a fixed seed so the assigned locations stay the same across runs.
random_selection <- Facilities_Data_filtered[
  sample(.N, min(18, .N))
]

random_selection <- random_selection[, .(Facility_Unit.ID, Latitude, Longitude, State, County)]

Fossil_Fuels_NPC_new[, index := .I]
random_selection[, index := .I]

# 56. We match the sampled locations to the proposed plants by row number.
Fossil_Fuels_NPC_new <- merge(
  Fossil_Fuels_NPC_new,
  random_selection,
  by = "index",
  all.x = TRUE
)

selected_cols <- Facility_Level_Results_unique[, .(Facility_Unit.ID, PM_lbs_mmBTU, CO, NH3, PM2.5, NOx, SO2, VOC, PM10)]
# 57. We check that each proposed plant has a reference unit for PM and damage rates.
selected_cols <- unique(selected_cols, by = "Facility_Unit.ID")
if (any(!Fossil_Fuels_NPC_new$Facility_Unit.ID %in% selected_cols$Facility_Unit.ID)) stop("Missing new-gas damage-location donor")
Fossil_Fuels_NPC_new <- merge(selected_cols, Fossil_Fuels_NPC_new, by = "Facility_Unit.ID")

# 58. We divide annual new gas generation in proportion to the capacity in service.
new_gas_expected <- Yearly_Results[New_Fossil_Fuel_TWh > 0, .(Year, Simulation, Pathway, Expected_TWh=New_Fossil_Fuel_TWh)]
setnames(Fossil_Fuels_NPC_new, "Year", "Commissioning_Year")
Fossil_Fuels_NPC_new <- as.data.table(tidyr::crossing(as.data.frame(Fossil_Fuels_NPC_new), Year=sort(unique(Yearly_Results$Year))))
Fossil_Fuels_NPC_new <- Fossil_Fuels_NPC_new[Commissioning_Year <= Year]
Fossil_Fuels_NPC_new[, Generation_share := Estimated_NameplateCapacity_MW / sum(Estimated_NameplateCapacity_MW), by=Year]
Yearly_Results <- merge(Yearly_Results, Fossil_Fuels_NPC_new, by="Year", all.x=TRUE, allow.cartesian=TRUE)
Yearly_Results <- Yearly_Results[New_Fossil_Fuel_TWh > 0]
if (anyNA(Yearly_Results$Generation_share)) stop("New-gas generation has no commissioned plant")
Yearly_Results[, New_Fossil_Fuel_TWh := New_Fossil_Fuel_TWh * Generation_share]
new_gas_allocated <- Yearly_Results[, .(Allocated_TWh=sum(New_Fossil_Fuel_TWh)), by=.(Year,Simulation,Pathway)]
new_gas_allocation_check <- merge(new_gas_expected,new_gas_allocated,by=c("Year","Simulation","Pathway"),all=TRUE)
if (anyNA(new_gas_allocation_check) || any(abs(new_gas_allocation_check$Expected_TWh-new_gas_allocation_check$Allocated_TWh)>1e-8)) stop("New-gas air-damage allocation does not conserve generation")
fwrite(new_gas_allocation_check,file.path(output_path,"New_gas_allocation_audit.csv"))

# 59. We use generation and heat input to calculate emissions at each new gas plant.
Yearly_Results[, total_HI_mmBtu := New_Fossil_Fuel_TWh * 1e6 * mean_Heat_Input_mmBtu / Estimated_NameplateCapacity_MW]
Yearly_Results[, PM_total_tonnes := total_HI_mmBtu * PM_lbs_mmBTU * lbs_tons_conversion]

# 60. We classify all gas PM as fine particles.
Yearly_Results[, PM2.5_tonnes := PM_total_tonnes]
Yearly_Results[, PM_coarse_tonnes := 0]

Yearly_Results[, total_NOx_tons := New_Fossil_Fuel_TWh * 1e6 * mean_NOx_lbs_MW * lbs_tons_conversion]
Yearly_Results[, total_SO2_tons := New_Fossil_Fuel_TWh * 1e6 * mean_SO2_lbs_MW * lbs_tons_conversion]

# 61. We estimate CO and VOC emissions from gas heat input.
Yearly_Results[, CO_tons := total_HI_mmBtu * 3.0e-02 * lbs_tons_conversion]

Yearly_Results[, VOC_tons := total_HI_mmBtu * 2.1e-03 * lbs_tons_conversion]

# 62. We value each pollutant at the assigned location.
Yearly_Results[, total_NOx_USD := total_NOx_tons * NOx]
Yearly_Results[, total_SO2_USD := total_SO2_tons * SO2]
Yearly_Results[, total_PM2.5_USD := PM2.5_tonnes * PM2.5]
Yearly_Results[, total_PM_coarse_USD := PM_coarse_tonnes * PM10]
Yearly_Results[, total_CO_USD := CO_tons * CO]
Yearly_Results[, total_VOC_USD := VOC_tons * VOC]

# 63. We sum new gas damages by year, simulation and pathway.
Yearly_Facility_Level_Results <- Yearly_Results[, .(
  total_NOx_USD = sum(total_NOx_USD, na.rm = TRUE),
  total_SO2_USD = sum(total_SO2_USD, na.rm = TRUE),
  total_PM2.5_USD = sum(total_PM2.5_USD, na.rm = TRUE),
  total_PM_coarse_USD = sum(total_PM_coarse_USD, na.rm = TRUE),
  total_CO_USD = sum(total_CO_USD, na.rm = TRUE),
  total_VOC_USD = sum(total_VOC_USD, na.rm = TRUE)
), by = .(Year, Simulation, Pathway)]

Yearly_Facility_Level_Results[, total_air_emission_USD := total_NOx_USD + total_SO2_USD + total_PM2.5_USD +
                                total_PM_coarse_USD + total_CO_USD + total_VOC_USD]

Yearly_Results$County <- gsub(" County", "", Yearly_Results$County)
# 64. We standardize county names when the grouped table includes a county.
if ("County" %in% names(Yearly_Facility_Level_Results)) Yearly_Facility_Level_Results$County <- gsub(" County", "", Yearly_Facility_Level_Results$County)

fwrite(Yearly_Results, file = file.path(output_path, "Facility_Level_Results_New.csv"), row.names = FALSE)
fwrite(Yearly_Facility_Level_Results, file = file.path(output_path, "Yearly_Facility_Level_Results_New.csv"), row.names = FALSE)

# 65. We calculate the present value of new gas damages for each simulation and pathway.
process_Air_Pollutant <- function(sim, path, data) {
  filtered_data <- data[Simulation == sim & Pathway == path]
  npv <- calculate_npv(filtered_data, discount_rate, base_year, "total_air_emission_USD")
  return(npv)
}

simulations <- unique(Yearly_Facility_Level_Results$Simulation)
Pathways <- unique(Yearly_Facility_Level_Results$Pathway)
npv_results <- list()

for (sim in simulations) {
  for (path in Pathways) {
    npv <- process_Air_Pollutant(sim, path, Yearly_Facility_Level_Results)
    npv_results[[paste0(sim, "_", path, "_Total_Air_Pollutant_NPV")]] <- npv
  }
}

combined_npvs_new <- rbindlist(lapply(names(npv_results), function(name) {
  parts <- strsplit(name, "_")[[1]]
  data.table(Simulation = parts[1], Pathway = parts[2], NPV = npv_results[[name]])
}), fill = TRUE)

fwrite(combined_npvs_new, file = file.path(output_path, "Air_Emissions_New.csv"), row.names = FALSE)

# 66. We apply the same mortality assumptions to new and existing plants.
mortality_million_USD_2006 <- 7.4

cpi_2006 <- filter(cpi_data, year(date) == 2006) %>% summarise(YearlyAvg = mean(value))

conversion_rate <- cpi_2024$YearlyAvg / cpi_2006$YearlyAvg

mortality_million_USD_2024 <- mortality_million_USD_2006 * conversion_rate

combined_npvs_new$NPV_millions <- combined_npvs_new$NPV /1e6
# 67. We use the same four pollutants for the AP4 mortality estimate.
if(air_model!="AP3_pipeline") {
 mortality_by_case <- Yearly_Facility_Level_Results[,.(mortality=sum(total_NOx_USD+total_SO2_USD+total_PM2.5_USD+total_VOC_USD)/AP4_VSL),by=.(Simulation,Pathway)]
 combined_npvs_new[,Simulation:=as.integer(Simulation)]
 combined_npvs_new <- merge(combined_npvs_new,mortality_by_case,by=c("Simulation","Pathway"),all.x=TRUE)
} else combined_npvs_new$mortality <- combined_npvs_new$NPV_millions / mortality_million_USD_2024

# 68. We assign new gas damages to the counties of the sampled units.
Yearly_County_Level_Results <- Yearly_Results[, .(
  total_NOx_USD = sum(total_NOx_USD, na.rm = TRUE),
  total_SO2_USD = sum(total_SO2_USD, na.rm = TRUE),
  total_PM2.5_USD = sum(total_PM2.5_USD, na.rm = TRUE),
  total_PM_coarse_USD = sum(total_PM_coarse_USD, na.rm = TRUE),
  total_CO_USD = sum(total_CO_USD, na.rm = TRUE),
  total_VOC_USD = sum(total_VOC_USD, na.rm = TRUE)
), by = .(Year, Simulation, Pathway, County, State)]

Yearly_County_Level_Results[, total_air_emission_USD := total_NOx_USD + total_SO2_USD + total_PM2.5_USD +
                              total_PM_coarse_USD + total_CO_USD + total_VOC_USD]
Yearly_County_Level_Results[, mortality_annual_person := total_air_emission_USD/ mortality_million_USD_2024/ 1e6]
if(air_model!="AP3_pipeline") Yearly_County_Level_Results[,mortality_annual_person:=(total_NOx_USD+total_SO2_USD+total_PM2.5_USD+total_VOC_USD)/AP4_VSL]

# 69. We discount county damages and sum mortality without discounting.
Yearly_County_Level_Results[, Year := as.numeric(as.character(Year))]

County_Level_NPV <- Yearly_County_Level_Results[, .(
  npv_NOx_USD = calculate_npv(.SD, discount_rate, base_year, "total_NOx_USD"),
  npv_SO2_USD = calculate_npv(.SD, discount_rate, base_year, "total_SO2_USD"),
  npv_PM2.5_USD = calculate_npv(.SD, discount_rate, base_year, "total_PM2.5_USD"),
  npv_PM_coarse_USD = calculate_npv(.SD, discount_rate, base_year, "total_PM_coarse_USD"),
  npv_CO_USD = calculate_npv(.SD, discount_rate, base_year, "total_CO_USD"),
  npv_VOC_USD = calculate_npv(.SD, discount_rate, base_year, "total_VOC_USD"),
  npv_total_air_emission_USD = calculate_npv(.SD, discount_rate, base_year, "total_air_emission_USD"),
  mortality_person = sum(mortality_annual_person)
), by = .(County, State, Simulation, Pathway)]

fwrite(County_Level_NPV, file = file.path(output_path, "Air_Emissions_County_Level_New.csv"), row.names = FALSE)

# 70. We combine existing and new plants within each simulation before we calculate percentiles.
combined_air <- rbindlist(list(combined_npvs[,.(Simulation,Pathway,NPV,mortality)],
 combined_npvs_new[,.(Simulation,Pathway,NPV,mortality)]))[,.(NPV=sum(NPV),mortality=sum(mortality)),by=.(Simulation,Pathway)]
summary_npvs <- combined_air[,.(mean_NPV=mean(NPV),min_NPV=min(NPV),max_NPV=max(NPV),
 P05_NPV=quantile(NPV,.05),P95_NPV=quantile(NPV,.95),
 mean_mortality=mean(mortality),min_mortality=min(mortality),max_mortality=max(mortality)),by=Pathway]
fwrite(summary_npvs,file.path(output_path,"Air_Emissions_ALL.csv"))
fwrite(combined_air,file.path(output_path,"Air_Emissions_per_simulation.csv"))

# 71. We combine the two county tables by simulation and pathway before we summarize damages.

existing_emissions <- fread(file.path(output_path, "Air_Emissions_County_Level_Existing.csv"))
new_emissions      <- fread(file.path(output_path, "Air_Emissions_County_Level_New.csv"))

county_air <- rbindlist(list(existing_emissions,new_emissions),fill=TRUE)[,
 .(npv_total_air_emission_USD=sum(npv_total_air_emission_USD)),by=.(County,State,Simulation,Pathway)]
fwrite(county_air,file.path(output_path,"County_costs_per_simulation.csv"))
final_county_summary <- county_air[,.(N=.N,total_mean_emission=mean(npv_total_air_emission_USD)/1e6,
 total_min_emission=min(npv_total_air_emission_USD)/1e6,total_max_emission=max(npv_total_air_emission_USD)/1e6,
 P05=quantile(npv_total_air_emission_USD,.05)/1e6,P95=quantile(npv_total_air_emission_USD,.95)/1e6),by=.(County,State,Pathway)]
fwrite(final_county_summary,file.path(output_path,"County_Level_Emissions_Summary_Total.csv"))
# 72. We report mortality by source county. 
