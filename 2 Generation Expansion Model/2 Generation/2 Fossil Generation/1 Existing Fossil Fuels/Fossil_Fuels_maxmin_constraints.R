library(data.table)
library(ggplot2)

npc_path <- file.path(Sys.getenv("PHASED_ROOT", unset=getwd()), "2 Generation Expansion Model/2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/1 Fossil Fuels Facilities Data/Fossil_Fuel_Facilities_Data.csv")
Fossil_Fuels_NPC <- fread(npc_path)

gen_path <- file.path(Sys.getenv("PHASED_ROOT", unset=getwd()), "2 Generation Expansion Model/2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/2 Fossil Fuels Generation and Emissions/Fossil_Fuel_Generation_Emissions.csv")
Fossil_Fuels_Gen <- fread(gen_path)

Dates <- seq.Date(as.Date("2025-01-01"), as.Date("2050-12-31"), by = "day")
full_grid <- CJ(Date = Dates, Hour = 1:24)
full_grid[, `:=`(Year = as.integer(format(Date, "%Y")),
                 DayLabel = as.integer(format(Date, "%j")))]

# 1. We calculate each unit's minimum and maximum across its generation percentiles.
hourly_max <- Fossil_Fuels_Gen[, .(
  max_gen_MW_hr = do.call(pmax, c(.SD, na.rm = TRUE)),
  min_gen_MW_hr = do.call(pmin, c(.SD, na.rm = TRUE))
), by = .(Facility_Unit.ID, DayLabel, Hour), .SDcols = patterns("^Gen_")]

hourly_max <- merge(
  hourly_max,
  Fossil_Fuels_NPC[, .(Facility_Unit.ID, Retirement_year)],
  by = "Facility_Unit.ID",
  all.x = TRUE
)

# 2. We apply each day and hour profile to matching dates in the simulation calendar.
merged_grid <- merge(
  full_grid,
  hourly_max,
  by = c("DayLabel", "Hour"),
  allow.cartesian = TRUE
)

# 3. We keep the January-based convention of the archived input table. At dispatch we map
# these limits to each active fleet year once, before adding the eligible proxy units.
# 4. We apply year-end retirement using the starting fleet in 2025 and the previous fleet year after that.
merged_grid <- merged_grid[Retirement_year >= 2025]
merged_grid[, is_retired := !is.na(Retirement_year) & Year >= Retirement_year & Year >= 2025]

# 5. We sum hourly unit limits with and without retirements.
hourly_totals <- merged_grid[, .(
  max_gen_hr_retirement_MW = sum(max_gen_MW_hr[is_retired == FALSE], na.rm = TRUE),
  max_gen_hr_no_retirement_MW  = sum(max_gen_MW_hr, na.rm = TRUE),
  min_gen_hr_retirement_MW = sum(min_gen_MW_hr[is_retired == FALSE], na.rm = TRUE),
  min_gen_hr_no_retirement_MW  = sum(min_gen_MW_hr, na.rm = TRUE)
), by = .(Date, Hour)]
hourly_totals[, DayLabel := as.integer(strftime(Date, format = "%j"))]

if (nrow(hourly_totals[is.na(max_gen_hr_retirement_MW)]) > 0) {
  print("NA in retired generation")
} else {
  print("No NA in retired generation")
}

if (nrow(hourly_totals[max_gen_hr_retirement_MW == 0]) > 0) {
  print("Zero retired generation")
} else {
  print("No zero retired generation")
}

if (nrow(hourly_totals[is.na(max_gen_hr_no_retirement_MW)]) > 0) {
  print("NA in active generation")
} else {
  print("No NA in active generation")
}

if (nrow(hourly_totals[max_gen_hr_no_retirement_MW == 0]) > 0) {
  print("Zero active generation")
} else {
  print("No zero active generation")
}

setkey(hourly_totals, Date, Hour)

day366 <- hourly_totals[DayLabel == 366]

day366[, prev_date := Date - 1]
# 6. We use January 1 of the same fleet year so the next year's retirements do not affect December 31.
day366[, next_date := Date - 365L]

hourly_totals[DayLabel == 366, `:=`(
  prev_retired = hourly_totals[day366, on = .(Date = prev_date, Hour), x.max_gen_hr_retirement_MW],
  next_retired = hourly_totals[day366, on = .(Date = next_date, Hour), x.max_gen_hr_retirement_MW],
  prev_no_retired = hourly_totals[day366, on = .(Date = prev_date, Hour), x.max_gen_hr_no_retirement_MW],
  next_no_retired = hourly_totals[day366, on = .(Date = next_date, Hour), x.max_gen_hr_no_retirement_MW]
)]

hourly_totals[DayLabel == 366 & !is.na(prev_retired) & !is.na(next_retired), `:=`(
  max_gen_hr_retirement_MW = (prev_retired + next_retired) / 2,
  max_gen_hr_no_retirement_MW = (prev_no_retired + next_no_retired) / 2
)]

hourly_totals[DayLabel == 366, `:=`(
  prev_min_retired = hourly_totals[day366, on = .(Date = prev_date, Hour), x.min_gen_hr_retirement_MW],
  next_min_retired = hourly_totals[day366, on = .(Date = next_date, Hour), x.min_gen_hr_retirement_MW],
  prev_min_no_retired = hourly_totals[day366, on = .(Date = prev_date, Hour), x.min_gen_hr_no_retirement_MW],
  next_min_no_retired = hourly_totals[day366, on = .(Date = next_date, Hour), x.min_gen_hr_no_retirement_MW]
)]

hourly_totals[DayLabel == 366 & !is.na(prev_min_retired) & !is.na(next_min_retired), `:=`(
  min_gen_hr_retirement_MW = (prev_min_retired + next_min_retired) / 2,
  min_gen_hr_no_retirement_MW = (prev_min_no_retired + next_min_no_retired) / 2
)]

hourly_totals[, c("prev_retired", "next_retired", "prev_no_retired", "next_no_retired",
                  "prev_min_retired", "next_min_retired", "prev_min_no_retired", "next_min_no_retired") := NULL]

hourly_long <- melt(hourly_totals,
                    id.vars = c("Date", "DayLabel", "Hour"),
                    measure.vars = c("max_gen_hr_retirement_MW", "max_gen_hr_no_retirement_MW"),
                    variable.name = "Retirement_Status",
                    value.name = "Total_Gen")

ggplot(hourly_long, aes(x = DayLabel, y = Total_Gen, color = factor(Hour))) +
  geom_line() +
  facet_grid(Retirement_Status ~ format(Date, "%Y"), scales = "free_x") +
  labs(x = "Day Label (Day of Year)",
       y = "Total Max Generation (MW/hr)",
       color = "Hour",
       title = "Hourly Total Maximum Generation by Retirement Status") +
  theme_minimal()

hourly_long <- melt(hourly_totals,
                    id.vars = c("Date", "DayLabel", "Hour"),
                    measure.vars = c("min_gen_hr_retirement_MW", "min_gen_hr_no_retirement_MW"),
                    variable.name = "Retirement_Status",
                    value.name = "Total_Gen")

ggplot(hourly_long, aes(x = DayLabel, y = Total_Gen, color = factor(Hour))) +
  geom_line() +
  facet_grid(Retirement_Status ~ format(Date, "%Y"), scales = "free_x") +
  labs(x = "Day Label (Day of Year)",
       y = "Total Min Generation (MW/hr)",
       color = "Hour",
       title = "Hourly Total Minimum Generation by Retirement Status") +
  theme_minimal()

dir_path <- file.path(Sys.getenv("PHASED_ROOT", unset=getwd()), "2 Generation Expansion Model/2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/2 Fossil Fuels Generation and Emissions")
if (!dir.exists(dir_path)) {
  dir.create(dir_path, recursive = TRUE)
}
output_path <- file.path(dir_path, "Fossil_Fuel_hr_maxmin.csv")
fwrite(hourly_totals, file = output_path)
