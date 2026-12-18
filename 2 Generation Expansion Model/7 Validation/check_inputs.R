# 1. We isolate the checks from any study inputs in the working copy.
options(phased.functions_only=TRUE)
base <- "2 Generation Expansion Model"
dispatch <- file.path(base, "5 Dispatch Curve")
tests <- file.path(base, "7 Validation")
source(file.path(dispatch, "dispatch_curve_base_v2.R"))
work <- commandArgs(TRUE)[1L]
stopifnot(dir.create(file.path(work, base)))
link <- function(path) {
  dest <- file.path(work, path)
  dir.create(dirname(dest), recursive=TRUE, showWarnings=FALSE)
  stopifnot(file.symlink(normalizePath(path, mustWork=TRUE), dest))
}
link(dispatch)
# We copy the tests because check_weather.py resolves its own path.
stopifnot(file.copy(tests, file.path(work, base), recursive=TRUE))
for (name in c("Fossil_Fuel_Facilities_Data.csv", "SMR_Facility_Data.csv",
               "CleanBaseload_Facility_Data.csv", "New_Fossil_Fuel_Facilities_Data.csv",
               "Operating_emission_models.rds", "Fossil_proxy_profiles.rds", "Imports_CF.csv")) {
  link(input_paths[[name]])
}
fixture <- function(name, x) {
  dest <- file.path(work, input_paths[[name]])
  dir.create(dirname(dest), recursive=TRUE, showWarnings=FALSE)
  fwrite(x, dest)
}
hours <- function(first, last) {
  days <- seq(as.Date(first), as.Date(last), by="day")
  data.table(Date=rep(days, each=24L), Hour=rep(1:24, length(days)))
}
# 2. We vary all three resources through the weather calendar, including leap days.
weather <- hours("2000-01-01", "2023-12-31")
weather[, `:=`(WeatherYear=year(Date), MonthDay=format(Date,"%m-%d"),
               Solar_CF=pmax(0, 1-abs(Hour-13)/6)*(.6+(.I%%31)/100),
               Onshore_CF=(5+.I%%37)/100, Offshore_CF=(10+.I%%53)/100)]
fixture("ISONE_joint_renewable_CF_2000-2023_EPT.csv", weather)

# 3. We vary hourly and yearly limits to test retirement lookup and interpolation.
limits <- hours("2025-01-01", "2050-12-31")
limits[, DayLabel:=yday(Date)]
top <- 12000 + limits$Hour*10 + limits$DayLabel/2
loss <- (year(limits$Date)-2024)*400
limits[, `:=`(max_gen_hr_retirement_MW=top-loss, max_gen_hr_no_retirement_MW=top,
              min_gen_hr_retirement_MW=(top-loss)/3, min_gen_hr_no_retirement_MW=top/3)]
fixture("Fossil_Fuel_hr_maxmin.csv", limits)

# 4. We use daily peaks to test charging and residual gas demand.
demand <- hours("2049-01-01", "2050-12-31")
demand[, Demand:=22000 + 17000*(Hour %in% 17:22) + 2500*sin(.I/96)]
fixture("demand_data.csv", demand)
cat("Using synthetic weather, hourly fleet limits and demand for offline checks.\n")
