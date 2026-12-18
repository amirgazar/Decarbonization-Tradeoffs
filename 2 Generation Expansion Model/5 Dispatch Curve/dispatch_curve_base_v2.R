
# 1. We use the same R, C and Python dispatch routines for local runs.
suppressPackageStartupMessages({
  library(data.table)
  library(lubridate)
  library(zoo)
})

# 2. We locate the dispatch code relative to this script when we run Rscript or source().
# 3. We use PHASED_ROOT only to override the project data and output directories.
script_path <- function() {
  name <- "dispatch_curve_base_v2.R"
  rel <- file.path("2 Generation Expansion Model", "5 Dispatch Curve", name)
  sourced <- unlist(lapply(sys.frames(), function(x) x$ofile))
  command <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value=TRUE))
  paths <- c(rev(sourced), command, name, rel, file.path(Sys.getenv("PHASED_ROOT",getwd()),rel))
  hits <- paths[basename(paths)==name & file.exists(paths)]
  if (!length(hits)) stop("Run this file with Rscript or source() from the project.")
  normalizePath(hits[1L], mustWork=TRUE)
}
if (!isTRUE(getOption("phased.functions_only", FALSE))) {
  script <- script_path()
  dispatch_dir <- dirname(script)
  rng_dir <- dispatch_dir
  proj_root <- normalizePath(Sys.getenv("PHASED_ROOT", file.path(dirname(script),"../..")), mustWork=TRUE)
  data_root <- Sys.getenv("PHASED_DATA_ROOT", file.path(dispatch_dir,"Local"))
  python <- Sys.getenv("PHASED_PYTHON", Sys.which("python3"))
}
run_python <- function(code, ...) {
  if (!nzchar(python)) stop("Set PHASED_PYTHON to your Python 3 executable.")
  helper <- tempfile(fileext=".py")
  on.exit(unlink(helper))
  writeLines(code, helper)
  if (system2(python, c("-B", shQuote(c(helper, ...)))) != 0L) stop("Python helper failed")
}

# 4. We advance one hour at a time. Storage_MW sets power and the duration sets energy capacity.
# 5. We use B1 and 2,000 hours for the local test. Setting phased.local_hours to zero selects 2025 through 2050.
cfg <- list(
  weather_clock = getOption("phased.weather_clock","EPT"),  # We read hours 1-24 as Eastern prevailing time labels.
  retirement_timing = getOption("phased.retirement_timing","end_of_year_BC"),
  rt_eff = 0.85,
  duration_hours = 8,
  inverter_col = "Inverter_MW",
  allow_grid_charging = FALSE,
  curtailment_only_charging = TRUE,  # We charge only from surplus clean generation and contracted imports.
  retention_hours = Inf,
  allow_multiday_carry = TRUE,
  unmet_usd_per_mwh = 3500
)

# We use --full for the 1,000 paired simulations. Short runs retain hourly files.
full_run <- identical(commandArgs(TRUE), "--full")
if (full_run) options(phased.local_pathways=c("A","B1","B2","B3","C1","C2","C3","D"),
                      phased.local_sims=1:1000, phased.local_hours=0L)
pathways <- getOption("phased.local_pathways", "B1")
sim_ids <- getOption("phased.local_sims", 1L)
local_test_hours <- getOption("phased.local_hours", 2000L)

# 6. We resolve the dispatch inputs by filename. We use the joint weather and proxy profiles bundled with this release.
input_paths <- c(
  "2 Generation Expansion Model/2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/2 Fossil Fuels Generation and Emissions/Fossil_proxy_profiles.rds",
  file.path("1 Decarbonization Pathways","Hourly_Installed_Capacity.csv"),
  file.path("2 Generation Expansion Model","2 Generation","1 Clean Generation","2 SMR","1 SMR Facility Data","SMR_Facility_Data.csv"),
  file.path("2 Generation Expansion Model","2 Generation","1 Clean Generation","3 Large nuclear hydro and bio","1 Clean Baseload Facility Data","CleanBaseload_Facility_Data.csv"),
  file.path("2 Generation Expansion Model","2 Generation","2 Fossil Generation","1 Existing Fossil Fuels","1 Fossil Fuels Facilities Data","Fossil_Fuel_Facilities_Data.csv"),
  file.path("2 Generation Expansion Model","2 Generation","2 Fossil Generation","2 New Fossil Fuels","1 New Fossil Fuels Facilities Data","New_Fossil_Fuel_Facilities_Data.csv"),
  "2 Generation Expansion Model/2 Generation/1 Clean Generation/1 Wind and Solar/1 Wind and Solar CF/ISONE_joint_renewable_CF_2000-2023_EPT.csv",
  file.path("2 Generation Expansion Model","2 Generation","2 Fossil Generation","1 Existing Fossil Fuels","2 Fossil Fuels Generation and Emissions","Fossil_Fuel_Generation_Emissions.csv"),
  file.path("2 Generation Expansion Model","3 Imports","1 Imports CF","Imports_CF.csv"),
  file.path("2 Generation Expansion Model","1 Demand","1 Hourly Demand","demand_data.csv"),
  file.path("2 Generation Expansion Model","2 Generation","2 Fossil Generation","1 Existing Fossil Fuels","2 Fossil Fuels Generation and Emissions","Fossil_Fuel_hr_maxmin.csv"),
  file.path("2 Generation Expansion Model","2 Generation","2 Fossil Generation","1 Existing Fossil Fuels","1 Fossil Fuels Facilities Data","Operating_emission_models.rds"),
  file.path("2 Generation Expansion Model","5 Dispatch Curve","Operating emission models.R")
)
names(input_paths) <- basename(input_paths)
resolve_input <- function(name) {
  roots <- unique(c(data_root,proj_root,Sys.getenv("PHASED_REFERENCE_ROOT",data_root)))
  paths <- as.vector(rbind(file.path(roots,name), file.path(roots,input_paths[[name]])))
  if (name %in% c("ISONE_joint_renewable_CF_2000-2023_EPT.csv","Fossil_proxy_profiles.rds"))
    paths <- c(file.path(proj_root,input_paths[[name]]), paths)
  hits <- paths[file.exists(paths)]
  if (length(hits)) normalizePath(hits[1],mustWork=TRUE) else NA_character_
}

# 7. We read the verified copies for this run.
load_dispatch_inputs <- function(data_root) {
  # 8. We read the local files and accept the matching input names from the previous input set.
  p <- function(...) {
    name <- basename(file.path(...))
    local <- file.path(data_root, name)
    if (file.exists(local)) return(local)
    archived <- c("Operating emission models.R" = "Operating emission models_R1.R",
                  "Operating_emission_models.rds" = "Operating_emission_models_R1.rds",
                  "Fossil_proxy_profiles.rds" = "Fossil_proxy_profiles_v3.rds")
    if (name %in% names(archived)) return(file.path(data_root, archived[[name]]))
    local
  }
  fread <- function(path, ...) data.table::fread(file=path, ...)
  Hourly_Installed_Capacity <- fread(p("Hourly_Installed_Capacity.csv"))

  SMR_Facility_Data <- fread(p("SMR_Facility_Data.csv"))

  CleanBaseload_Facility_Data <- fread(p("CleanBaseload_Facility_Data.csv"))

  # 9. We retain the starting fleet so each unit keeps its draw position after retirement.
  Fossil_Fuels_NPC <- fread(p("Fossil_Fuel_Facilities_Data.csv"))
  Fossil_Fuels_NPC$Ramp <- ceiling(Fossil_Fuels_NPC$Ramp)
  Fossil_Fuels_NPC$Ramp_MWh <- Fossil_Fuels_NPC$Estimated_NameplateCapacity_MW / Fossil_Fuels_NPC$Ramp
  Fossil_Fuels_NPC <- Fossil_Fuels_NPC[Retirement_year >= 2025]

  New_Fossil_Fuels_NPC <- fread(p("New_Fossil_Fuel_Facilities_Data.csv"))

  Fossil_Fuels_hr_maxmin <- fread(p("Fossil_Fuel_hr_maxmin.csv"))
  # 10. We align the native limits before adding the eight proxy profiles.
  align_retirement_limits(Fossil_Fuels_hr_maxmin, Fossil_Fuels_NPC$Retirement_year)

  # 11. We read solar, onshore wind and offshore wind from one weather table.
  Joint_CF <- validate_joint(fread(p("ISONE_joint_renewable_CF_2000-2023_EPT.csv")))

  # 12. We sample hourly generation first and apply emission rates to the final unit output.
  fossil_input_path <- p("Fossil_Fuel_Generation_Emissions.csv")
  fossil_columns <- names(fread(fossil_input_path,nrows=0))
  profile_columns <- c("DayLabel","Hour","Facility_Unit.ID",paste0("Gen_",1:99))
  if (!all(profile_columns %in% fossil_columns)) stop("Missing generation percentile columns")
  Fossil_Fuels_Gen <- fread(fossil_input_path,select=profile_columns)
  operating_model_helper <- p("Operating emission models.R")
  source(operating_model_helper,local=TRUE)
  operating_model_path <- p("Operating_emission_models.rds")
  Operating_emission_models <- readRDS(operating_model_path)
  fleet_hash <- unname(tools::md5sum(p("Fossil_Fuel_Facilities_Data.csv")))
  r1v2_validate_artifact(Operating_emission_models,Fossil_Fuels_NPC,fleet_hash)
  if(!identical(Operating_emission_models$model_code_md5,unname(tools::md5sum(operating_model_helper))))stop("Operating emissions helper differs from the fitted model")

  # 13. We use the recipient unit's operating rates for each proxy profile.
  Fossil_Fuels_Gen <- attach_proxy_profiles(Fossil_Fuels_NPC, Fossil_Fuels_Gen,
    Fossil_Fuels_hr_maxmin, readRDS(p("Fossil_proxy_profiles.rds")), fleet_hash)

  Imports_CF <- fread(p("Imports_CF.csv"))

  Demand_data <- fread(p("demand_data.csv"))

  setkey(Hourly_Installed_Capacity, Year, DayLabel, Hour, Pathway)
  setkey(Imports_CF, DayLabel, Percentile)
  # 14. We index fossil rows by position to avoid sorting 99 percentile columns.
  setkey(Demand_data, Date, Hour)
  setkey(Fossil_Fuels_hr_maxmin, Date, Hour)

  if (anyDuplicated(Fossil_Fuels_NPC$Facility_Unit.ID)) stop("Duplicate fleet ID")
  if (anyDuplicated(Fossil_Fuels_Gen,by=c("DayLabel","Hour","Facility_Unit.ID"))) stop("Duplicate fossil profile key")
  if (anyDuplicated(Imports_CF,by=c("DayLabel","Percentile"))) stop("Duplicate import key")
  if (anyDuplicated(Demand_data,by=c("Date","Hour"))) stop("Duplicate demand hour")
  environment()
}

# 15. We check each missing unit against the inventory before attaching its proxy.
attach_proxy_profiles <- function(fleet, profiles, limits, bundle, fleet_hash, timing=cfg$retirement_timing) {
  ids <- c("3734_A","3734_B","3754_CT1","3754_CT2","51026_1","56189_4","56189_5","56189_7")
  missing <- setdiff(fleet$Facility_Unit.ID, unique(profiles$Facility_Unit.ID))
  if (!setequal(missing, ids) || !setequal(fleet[is.na(min_gen_MW) & is.na(max_gen_MW), Facility_Unit.ID],ids))
    stop("Missing unit list has changed. Review proxy profiles before dispatch.")
  if (!identical(bundle$version,"heat_and_wood_v1") || !identical(bundle$fleet_md5,fleet_hash))
    stop("Proxy profile or fleet checksum mismatch")
  x <- bundle$profiles
  if (!is.data.table(x)) x <- as.data.table(x)
  fields <- paste0("Gen_",1:99)
  stopifnot(identical(names(x),c("DayLabel","Hour","Facility_Unit.ID",fields)),
            setequal(x$Facility_Unit.ID,ids),nrow(x)==length(ids)*8784L,
            all(x$Hour %in% 1:24),all(x$DayLabel %in% 1:366),
            !anyDuplicated(x,by=c("Facility_Unit.ID","DayLabel","Hour")))
  target <- fleet[match(ids,Facility_Unit.ID)]
  stopifnot(all(is.finite(target$Ramp_MWh) & target$Ramp_MWh>0))
  ceiling <- target$Estimated_NameplateCapacity_MW[match(x$Facility_Unit.ID,ids)]
  ceiling <- ceiling + 1e-8
  prev <- 0
  for (field in fields) {
    v <- x[[field]]
    if (any(!is.finite(v) | v<prev | v>ceiling)) stop("Invalid proxy percentile ", field)
    prev <- v
  }

  # 16. We add proxy capacity to both fleet limits and apply retirements only to B and C.
  key <- (limits$DayLabel-1L)*24L+limits$Hour
  yrs <- year(limits$Date)
  stopifnot(all(key %in% 1:8784),!anyNA(yrs))
  add_all <- add_bc <- numeric(nrow(limits))
  # 17. We use each active unit's 99th percentile as its contribution to the hourly ceiling.
  slot <- (x$DayLabel-1L)*24L + x$Hour
  unit <- match(x$Facility_Unit.ID,ids)
  upper <- numeric(nrow(x))
  upper[(unit-1L)*8784L+slot] <- x$Gen_99
  for (j in seq_along(ids)) {
    add <- upper[(j-1L)*8784L+key]
    add_all <- add_all + add
    add_bc <- add_bc + add*active_in_year(yrs, target$Retirement_year[j], timing)
  }
  limits[, `:=`(max_gen_hr_no_retirement_MW=max_gen_hr_no_retirement_MW+add_all,
                max_gen_hr_retirement_MW=max_gen_hr_retirement_MW+add_bc)]
  # 18. We bound estimated profiles between zero and nameplate capacity in MW.
  # 19. We retain fractional ratings when the input maximum is an integer column.
  fleet[, max_gen_MW := as.numeric(max_gen_MW)]
  fleet[, Proxy_profile := Facility_Unit.ID %in% ids]
  fleet[Proxy_profile==TRUE, `:=`(min_gen_MW=0, max_gen_MW=Estimated_NameplateCapacity_MW)]
  rbindlist(list(profiles,x),use.names=TRUE)
}

# 20. We keep B and C units through December of the listed year. We retain January retirement for archived runs.
active_in_year <- function(years, retirements, timing=cfg$retirement_timing) {
  if (identical(timing,"end_of_year_BC")) return(years <= retirements)
  if (identical(timing,"start_of_year_BC")) return(years < retirements)
  stop("Unknown retirement timing")
}

align_retirement_limits <- function(limits, retirements, timing=cfg$retirement_timing) {
  dates <- as.Date(limits$Date)
  yrs <- year(dates)
  cols <- c("max_gen_hr_retirement_MW", "min_gen_hr_retirement_MW")
  if (identical(timing,"end_of_year_BC")) {
    # 21. We use the starting fleet in 2025. For later years we look up the previous year's
    # January-retirement limits by day label and hour to preserve the hourly profile.
    slot <- (yrs-2025L)*8784L + (limits$DayLabel-1L)*24L + limits$Hour
    rows <- which(yrs > 2025L & limits$DayLabel != 366L)
    prior <- match(slot[rows]-8784L, slot)
    if (anyNA(slot) || anyDuplicated(slot) || anyNA(prior)) stop("Invalid hourly fleet limit keys")
    for (col in cols) {
      values <- copy(limits[[sub("_retirement_", "_no_retirement_", col, fixed=TRUE)]])
      values[rows] <- limits[[col]][prior]
      set(limits, j=col, value=values)
    }
    idx <- which(limits$DayLabel == 366L)
  } else if (identical(timing,"start_of_year_BC")) {
    idx <- which(limits$DayLabel == 366L & (yrs + 1L) %in% retirements)
  } else stop("Unknown retirement timing")
  # 22. We average day 365 and January 1 within the same fleet year for day 366.
  if (!length(idx)) return(invisible(NULL))
  keys <- as.numeric(dates) * 24 + limits$Hour
  prev <- match(keys[idx] - 24, keys)
  jan1 <- match(keys[idx] - 365 * 24, keys)
  if (anyNA(prev) || anyNA(jan1)) stop("Missing day 365 or day 1 fleet limits")
  for (col in cols) {
    values <- (limits[[col]][prev] + limits[[col]][jan1]) / 2
    stopifnot(all(is.finite(values)))
    set(limits, i=idx, j=col, value=values)
  }
  invisible(NULL)
}

# 23. We generate matched random draws for each simulation.
# 24. We use the same fleet order and simulation stream across all pathways.
bind_dispatch <- function(inputs, sim, draws) {
  env <- new.env(parent=inputs)
  env$Random_sequence <- vector("list",sim)
  env$Random_sequence[[sim]] <- draws
  for (key in c("dispatch_curve","dispatch_curve_adjustments","dispatch_curve_calibrations")) {
    fun <- get(key,mode="function")
    environment(fun) <- env
    assign(key,fun,envir=env)
  }
  env
}

read_draws <- function(path,hours,units) {
  n <- as.integer(hours*(6L+units))
  stopifnot(length(n)==1L,n>0L,file.info(path)$size==n)
  x <- readBin(path,what="integer",n=n,size=1L,signed=FALSE)
  stopifnot(length(x)==n,min(x)>=1L,max(x)<=99L)
  x
}

# 25. We reserve the first position for weather and leave positions 2 and 3 unused.
# 26. We use the next three draws for imports, then one draw per unit in inventory order.
draw_offsets <- function(hours, units, draws) {
  width <- 6L + units
  if (hours < 1L || length(draws) < hours * width)
    stop("Insufficient percentiles for the hourly grid.")
  (seq_len(hours) - 1L) * width
}

# 27. We check that all three technologies share the full hourly calendar.
validate_joint <- function(x) {
  setnames(x, "Hour", "LocalHour")
  days <- seq(as.Date("2000-01-01"), as.Date("2023-12-31"), by = "day")
  setorder(x, WeatherYear, MonthDay, LocalHour)
  stopifnot(nrow(x) == length(days)*24L,
            all(x$WeatherYear == rep(as.integer(format(days,"%Y")), each=24L)),
            all(x$MonthDay == rep(format(days,"%m-%d"), each=24L)),
            all(as.Date(x$Date) == rep(days,each=24L)),
            all(x$LocalHour == rep(1:24,length(days))))
  for (k in c("Solar_CF","Onshore_CF","Offshore_CF")) {
    v <- x[[k]]
    if (!is.numeric(v) || any(!is.finite(v) | v < 0 | v > 1)) stop("Invalid joint CF: ",k)
  }
  setkey(x, WeatherYear, MonthDay, LocalHour)
  x
}

# 28. We match leap years and take the first draw in 1-90 for 18 ordinary years or 1-96 for six leap years.
# 29. We give each eligible weather year the same number of accepted values.
pick_weather_year <- function(model_year, draws) {
  pool <- 2000:2023
  pool <- pool[lubridate::leap_year(pool) == lubridate::leap_year(model_year)]
  n <- length(pool)
  selected <- match(TRUE, draws <= (99L %/% n) * n)
  if (is.na(selected)) stop("No eligible annual weather draw for ", model_year)
  pool[1L + (draws[selected] - 1L) %% n]
}

sample_weather <- function(dates, hours, weather_draws, joint) {
  if (!identical(cfg$weather_clock,"EPT")) stop("Annual sampling requires EPT-labelled model hours")
  stopifnot(length(dates)>0L, length(dates)==length(hours), !anyNA(dates),
            all(hours %in% 1:24), length(weather_draws)==length(hours),
            all(weather_draws %in% 1:99))
  # 30. We use hourly labels directly so daylight saving changes do not shift the model calendar.
  keys <- data.table(ModelYear=lubridate::year(dates), MonthDay=format(dates,"%m-%d"),
                     LocalHour=hours, WeatherDraw=weather_draws)
  keys[, WeatherYear := pick_weather_year(ModelYear[1L],WeatherDraw), by=ModelYear]
  pos <- joint[keys, on=.(WeatherYear,MonthDay,LocalHour), which=TRUE]
  if (length(pos)!=length(hours) || anyNA(pos)) stop("Missing or duplicated joint weather key")
  joint[pos,.(WeatherYear,MonthDay,LocalHour,Solar_CF,Onshore_CF,Offshore_CF)]
}


# 31. We pass hourly limits to the same C routine for the initial and reconciled schedules.
priority_schedule <- function(d, gas_cf, sampled=NULL, fleet=NULL) {
  n <- nrow(d)
  m <- if (is.null(fleet)) 0L else nrow(fleet)
  nr <- if (is.null(sampled)) 0L else nrow(sampled)
  stopifnot(n>0L, n*as.double(m)<.Machine$integer.max,
            length(gas_cf)==1L, is.finite(gas_cf), gas_cf>=0, gas_cf<=1,
            cfg$duration_hours==8, is.infinite(cfg$retention_hours),
            cfg$rt_eff>0, cfg$rt_eff<=1, cfg$allow_multiday_carry,
            !cfg$allow_grid_charging, cfg$curtailment_only_charging)
  # 32. We calculate charging headroom before adding spot imports or fossil output.
  input <- with(d, cbind(Demand - (Nonbiomass_Clean_MWh + Long_Term_Imports_HQ_MWh),
              Biomass_available_MWh, Storage_MW*cfg$duration_hours, battery_power_limit,
              New_NG_MW*gas_cf, Spot_Market_Imports_HQ_MWh + Import_NYISO_MWh + Import_NBSO_MWh,
              Old_Fossil_Fuels_hr_max_MWh))
  bounds <- if (m) with(fleet,cbind(min_gen_MW,max_gen_MW,Ramp_MWh)) else numeric()
  req <- if (m) d$Old_Fossil_Fuels_net_MWh else numeric()
  unit <- if (nr) match(sampled$Facility_Unit.ID,fleet$Facility_Unit.ID) else integer()
  stopifnot(length(input)==7*n, length(bounds)==3*m, length(req)==if (m) n else 0L,
            length(unit)==nr, length(sampled$hour_row)==nr, length(sampled$Gen_MWh)==nr,
            !anyNA(unit), all(req>=0), !is.unsorted(sampled$hour_row))
  labels <- c("soc","charge","discharge","bio","gas","spot","floor","flex","request","old")
  z <- .C("phased_dispatch", as.integer(c(n,m,nr)), as.double(input),
          as.double(sqrt(cfg$rt_eff)), as.double(req), as.integer(sampled$hour_row),
          as.integer(unit), as.double(sampled$Gen_MWh), as.double(bounds),
          used=double(nr), generation=double(n*m), output=double(n*length(labels)),
          status=integer(1))
  if (z$status!=0L) {
    reasons <- c("dimensions or efficiency","memory","unit bounds","input row",
                 "negative capacity","unit output","ramp")
    stop("Priority dispatch failed its check for ",reasons[z$status])
  }
  plan <- as.data.table(matrix(z$output,nrow=n))
  setnames(plan,labels)
  list(plan=plan,used=z$used,generation=z$generation)
}

dispatch_curve <- function(sim, pathway) {
  # 33. We align capacity and demand by date and hour for the selected pathway.
  cap_data <- Hourly_Installed_Capacity[Pathway == pathway & Year >= 2025]
  dispatch_data <- merge(Demand_data, cap_data, by = c("Date", "Hour"))
  dispatch_data[, `:=`(Simulation = sim)]
  setorder(dispatch_data, Date, Hour)

  # 34. We retain the same import and unit indices across pathways.
  random_vector <- Random_sequence[[sim]]
  base_indices <- draw_offsets(nrow(dispatch_data), uniqueN(Fossil_Fuels_NPC$Facility_Unit.ID), random_vector)
  dispatch_data[, Percentile_ImpHQ    := random_vector[base_indices + 4L]]
  dispatch_data[, Percentile_ImpNYISO := random_vector[base_indices + 5L]]
  dispatch_data[, Percentile_ImpNBSO  := random_vector[base_indices + 6L]]

  # 35. We draw one complete historical year for all three renewable technologies.
  weather <- sample_weather(dispatch_data$Date, dispatch_data$Hour,
                            random_vector[base_indices + 1L], Joint_CF)
  dispatch_data <- cbind(dispatch_data,weather)

  dispatch_data <- merge(dispatch_data,
                         Imports_CF[, .(DayLabel, Percentile, imports_QC)],
                         by.x = c("DayLabel", "Percentile_ImpHQ"),
                         by.y = c("DayLabel", "Percentile"),
                         all.x = TRUE)
  setnames(dispatch_data, "imports_QC", "Import_HQ_CF")

  dispatch_data <- merge(dispatch_data,
                         Imports_CF[, .(DayLabel, Percentile, imports_NYISO)],
                         by.x = c("DayLabel", "Percentile_ImpNYISO"),
                         by.y = c("DayLabel", "Percentile"),
                         all.x = TRUE)
  setnames(dispatch_data, "imports_NYISO", "Import_NYISO_CF")

  dispatch_data <- merge(dispatch_data,
                         Imports_CF[, .(DayLabel, Percentile, imports_NBSO)],
                         by.x = c("DayLabel", "Percentile_ImpNBSO"),
                         by.y = c("DayLabel", "Percentile"),
                         all.x = TRUE)
  setnames(dispatch_data, "imports_NBSO", "Import_NBSO_CF")

  # 36. We multiply installed MW by the hourly capacity factor for each one-hour interval.
  dispatch_data[, Solar_MWh    := Solar_MW * Solar_CF]
  dispatch_data[, Onshore_MWh  := Onshore_Wind_MW * Onshore_CF]
  dispatch_data[, Offshore_MWh := Offshore_Wind_MW * Offshore_CF]

  nuclear_CF <- as.numeric(CleanBaseload_Facility_Data[technology == "Nuclear", value])
  hydro_CF   <- as.numeric(CleanBaseload_Facility_Data[technology == "Hydropower", value])
  bio_CF     <- as.numeric(CleanBaseload_Facility_Data[technology == "Biopower", value])

  dispatch_data[, Nuclear_MWh := Nuclear_MW * nuclear_CF]
  dispatch_data[, Hydro_MWh   := Hydropower_MW * hydro_CF]
  # 37. We limit biomass to demand left after non-biomass clean output and contracted imports.
  dispatch_data[, Biomass_available_MWh := Biomass_MW * bio_CF]
  dispatch_data[, Biomass_MWh := 0.0]

  SMR_CF <- SMR_Facility_Data$CF
  dispatch_data[, SMR_MWh := SMR_MW * SMR_CF]

  dispatch_data[, Clean_MWh := Solar_MWh + Onshore_MWh + Offshore_MWh +
                  Nuclear_MWh + Hydro_MWh + Biomass_MWh + SMR_MWh]
  dispatch_data[, Nonbiomass_Clean_MWh := Clean_MWh]

  # 38. We report potential renewable output before curtailment.
  dispatch_data[, `:=`(Solar_AF = Solar_CF, Onshore_AF = Onshore_CF, Offshore_AF = Offshore_CF)]
  setorder(dispatch_data, Date, Hour)

  if (!is.numeric(dispatch_data$Storage_MW) || any(!is.finite(dispatch_data$Storage_MW) | dispatch_data$Storage_MW < 0))
    stop("Storage_MW must contain finite, nonnegative installed power ratings")
  dispatch_data[, inverter_limit_MW := Storage_MW]
  if (cfg$inverter_col %in% names(dispatch_data))
    dispatch_data[, inverter_limit_MW := pmin(get(cfg$inverter_col),Storage_MW,na.rm=TRUE)]
  dispatch_data[, battery_power_limit := pmax(0, inverter_limit_MW)]

  # 39. We fix contracted Québec deliveries at 95% of capacity and cap each spot link at 95%.
  imports_max_CF <- 0.95
  dispatch_data[, `:=`(Import_HQ_CF = pmin(imports_max_CF, pmax(0, Import_HQ_CF)),
                       Import_NYISO_CF = pmin(imports_max_CF, pmax(0, Import_NYISO_CF)),
                       Import_NBSO_CF = pmin(imports_max_CF, pmax(0, Import_NBSO_CF)))]
  dispatch_data[, Spot_Market_Imports_HQ_MWh := Spot_Market_Imports_HQ_MW * Import_HQ_CF]
  dispatch_data[, Import_NYISO_MWh    := Imports_NYISO_MW * Import_NYISO_CF]
  dispatch_data[, Import_NBSO_MWh     := Imports_NBSO_MW * Import_NBSO_CF]
  dispatch_data[, Long_Term_Imports_HQ_MWh := Long_Term_Imports_HQ_MW * imports_max_CF]
  dispatch_data[, Total_import_MWh := Long_Term_Imports_HQ_MWh + Spot_Market_Imports_HQ_MWh +
                  Import_NYISO_MWh + Import_NBSO_MWh]
  dispatch_data[, Total_import_max_MWh :=
                  (Long_Term_Imports_HQ_MW + Spot_Market_Imports_HQ_MW + Imports_NYISO_MW + Imports_NBSO_MW) * imports_max_CF]

  max_col <- if (pathway %in% c("A","D")) "max_gen_hr_no_retirement_MW" else "max_gen_hr_retirement_MW"
  dispatch_data <- merge(dispatch_data,
             Fossil_Fuels_hr_maxmin[,.(Date,Hour,Old_Fossil_Fuels_hr_max_MWh=get(max_col))],
             by=c("Date","Hour"),all.x=TRUE)
  setorder(dispatch_data,Date,Hour)

  # 40. We use storage and new gas before scheduled spot imports on every pathway.
  pre <- priority_schedule(dispatch_data,unique(New_Fossil_Fuels_NPC$CF))$plan
  dispatch_data[, Biomass_MWh := pre$bio]
  dispatch_data[, Biomass_curtailed_MWh := Biomass_available_MWh - Biomass_MWh]
  dispatch_data[, Clean_MWh := Nonbiomass_Clean_MWh + Biomass_MWh]
  dispatch_data[, surplus_clean_imp := (Clean_MWh + Long_Term_Imports_HQ_MWh) - Demand]
  dispatch_data[, deficit_clean_imp := pmax(0,-surplus_clean_imp)]
  eta <- sqrt(cfg$rt_eff)
  dispatch_data[, Storage_status := pre$soc]
  dispatch_data[, Battery_charge_grid := pre$charge]
  dispatch_data[, Battery_discharge_grid := pre$discharge]
  dispatch_data[, Battery_flow := Battery_charge_grid*eta - Battery_discharge_grid/eta]
  dispatch_data[, New_Fossil_Fuel_MWh := pre$gas]
  dispatch_data[, Old_Fossil_Fuels_net_MWh := pre$request]
  dispatch_data[, Initial_scheduled_spot_MWh := pre$spot]

  # 41. We record the first balance before applying unit minima and ramp limits.
  dispatch_data[, initial_gap := Demand + Battery_charge_grid - Clean_MWh -
                  Battery_discharge_grid - Old_Fossil_Fuels_net_MWh - New_Fossil_Fuel_MWh - Total_import_MWh]
  dispatch_data[, Total_import_net_MWh := Total_import_MWh +
                  pmin(pmax(0,initial_gap),pmax(0,Total_import_max_MWh-Total_import_MWh)) -
                  pmin(pmax(0,-initial_gap), Spot_Market_Imports_HQ_MWh +
                       Import_NYISO_MWh + Import_NBSO_MWh)]
  dispatch_data[, initial_net := Total_import_net_MWh - Total_import_MWh - initial_gap]
  dispatch_data[, Shortage_MWh := round(pmax(0,-initial_net),2)]
  dispatch_data[, Curtailments_MWh := round(pmax(0,initial_net),2)]
  dispatch_data[, Balance_residual := round(initial_net + Shortage_MWh - Curtailments_MWh,6)]
  stopifnot(max(abs(dispatch_data$Balance_residual)) <= 0.005001)
  dispatch_data[, c("initial_net","initial_gap") := NULL]

  dispatch_data[, c("Percentile_ImpNBSO","Percentile_ImpNYISO","Percentile_ImpHQ") := NULL]
  return(dispatch_data)
}

dispatch_curve_adjustments <- function(results) {
  sim <- results$Simulation[1]
  pathway <- results$Pathway[1]
  random_vector <- Random_sequence[[sim]]
  unique_units <- unique(Fossil_Fuels_NPC$Facility_Unit.ID)
  base_indices <- draw_offsets(nrow(results), length(unique_units), random_vector)

  # 42. We keep retired units in the draw sequence so other units retain their assigned draws.
  # 43. We index each unit's day and hour once and reuse the index across model years.
  fleet <- Fossil_Fuels_NPC
  stopifnot(length(unique_units)==nrow(fleet),nrow(results)>0L)
  years <- year(results$Date)
  hour_slot <- (results$DayLabel-1L)*24L + results$Hour
  source_slot <- (Fossil_Fuels_Gen$DayLabel-1L)*24L + Fossil_Fuels_Gen$Hour
  source_unit <- match(Fossil_Fuels_Gen$Facility_Unit.ID, unique_units)
  selected <- which(!is.na(source_unit) & source_slot %in% unique(hour_slot))
  rows_by_unit <- split(selected, factor(source_unit[selected],levels=seq_along(unique_units)))
  fields <- paste0("Gen_",1:99)
  requests <- results$Old_Fossil_Fuels_net_MWh
  no_retirement <- pathway %in% c("A","D")

  # 44. We count consecutive model hours from the start of each day.
  clock <- as.integer(as.Date(results$Date))*24L + as.integer(results$Hour)-1L
  stopifnot(!anyNA(clock), !is.unsorted(clock,strictly=TRUE), all(hour_slot %in% 1:8784))
  ticks <- seq.int(clock[1L],clock[length(clock)])
  positions <- clock-clock[1L]+1L
  dates_utc <- as.Date(as.numeric(ticks %/% 24L),origin="1970-01-01")
  hours_utc <- as.numeric(ticks %% 24L + 1L)
  labels_utc <- as.integer(format(dates_utc,"%j"))

  sampled <- rbindlist(lapply(seq_along(unique_units),function(j) {
    rows <- rows_by_unit[[j]]
    if (!length(rows)) return(NULL)
    lookup <- rep.int(NA_integer_,8784L)
    if (anyDuplicated(source_slot[rows])) stop("Duplicate profile hour for ",unique_units[j])
    lookup[source_slot[rows]] <- seq_along(rows)
    source_row <- lookup[hour_slot]
    # 45. We apply the fleet limit's retirement convention to B and C and retain all units in A and D.
    hit <- which(!is.na(source_row) & (no_retirement | active_in_year(years, fleet$Retirement_year[j])))
    if (!length(hit)) return(NULL)
    percentile <- random_vector[base_indices[hit]+6L+j]
    profiles <- vapply(fields,function(field) as.numeric(Fossil_Fuels_Gen[[field]][rows]),
                       numeric(length(rows)),USE.NAMES=FALSE)
    gen <- profiles[source_row[hit]+length(rows)*(percentile-1L)]
    if (any(!is.finite(gen) | gen<0)) stop("Invalid sampled fossil availability")
    lower <- fleet$min_gen_MW[j]
    upper <- fleet$max_gen_MW[j]
    if (!is.finite(lower) || !is.finite(upper) || lower<0 || lower>upper)
      stop("Invalid unit minimum/maximum generation bounds")
    gen <- pmin(gen,upper)
    data.table(hour_row=hit, Facility_Unit.ID=unique_units[j], Gen_MWh=gen,
               CF_hr=gen/fleet$Estimated_NameplateCapacity_MW[j])
  }))

  # 46. We sort each hour by capacity factor and unit ID. The scheduler allocates from the high end.
  # 47. We reserve output required by unit minima and ramps before recalculating storage.
  # 48. We assign flexible existing units only the demand still unmet.
  setorder(sampled,hour_row,CF_hr,Facility_Unit.ID)
  if (length(ticks)!=nrow(results) || any(positions!=seq_len(nrow(results))))
    stop("Reconciliation requires consecutive regional hours")
  rerun <- priority_schedule(results,unique(New_Fossil_Fuels_NPC$CF),sampled,fleet)
  plan <- rerun$plan
  generation <- rerun$generation
  sampled[, Gen_MWh_used := rerun$used]
  sampled[, c("Gen_MWh","CF_hr") := NULL]
  rm(rerun)
  setorder(sampled,Facility_Unit.ID,hour_row)

  # 49. We keep each unit's active span and delay rounding until after the hourly totals.
  results_updated <- sampled[, {
    j <- match(.BY[[1L]],unique_units)
    pos <- positions[hour_row]
    span <- seq.int(pos[1L],pos[.N])
    n <- length(span)
    at <- pos-pos[1L]+1L
    used <- rep.int(NA_real_,n)
    used[at] <- Gen_MWh_used
    net <- numeric(n)
    net[at] <- requests[hour_row]
    present <- is.finite(used)
    adj <- generation[(span-1L)*length(unique_units)+j]
    supported <- !present & adj>0
    eligible <- present | supported
    if (any(!is.finite(adj) | adj<0 | adj>fleet$max_gen_MW[j]+1e-7 |
            (eligible & adj<fleet$min_gen_MW[j]-1e-7)) ||
        any(abs(diff(adj))>fleet$Ramp_MWh[j]+1e-7))
      stop("Final dispatch violates operating bounds or ramps for ",unique_units[j])
    proxy <- isTRUE(fleet$Proxy_profile[j])
    list(Date=dates_utc[span],Hour=hours_utc[span],DayLabel=labels_utc[span],
         Old_Fossil_Fuels_net_MWh=net,Gen_MWh_used=used,
         Proxy_profile_available=present & proxy, Historical_profile_available=present & !proxy,
         Gen_MWh_adj=adj, Ramp_supported_missing_hour=supported, Profile_or_ramp_eligible=eligible)
  },by=Facility_Unit.ID]
  rm(sampled,generation)

  # 50. We multiply final generation by the operating rates for each unit's load and ramp.
  rate_columns <- c("CO2_ton_per_MWh","NOx_lb_per_MWh","SO2_lb_per_MWh","HI_mmBtu_per_MWh")
  results_updated[, (rate_columns) := {
    entry <- Operating_emission_models$units[[as.character(.BY[[1]])]]
    if(is.null(entry))stop("Missing fitted operating-rate unit: ",.BY[[1]])
    gen <- Gen_MWh_adj; previous <- shift(gen); tick <- as.numeric(Date)*24+Hour
    consecutive <- !is.na(previous)&previous>0&tick-shift(tick)==1
    unname(r1v2_predict_unit(gen,previous,consecutive,entry))
  },by=Facility_Unit.ID]
  results_updated[, `:=`(CO2_tons=Gen_MWh_adj*CO2_ton_per_MWh,NOx_lbs=Gen_MWh_adj*NOx_lb_per_MWh,SO2_lbs=Gen_MWh_adj*SO2_lb_per_MWh,HI_mmBtu=Gen_MWh_adj*HI_mmBtu_per_MWh)]
  setkey(results_updated,Facility_Unit.ID)
  return(list(facility=results_updated,plan=plan))
}

dispatch_curve_calibrations <- function(dispatch_curve_results, fossil_fuels_hourly_results, plan) {
  fossil_agg <- fossil_fuels_hourly_results[
    , .(Old_Fossil_Fuels_adj_MWh = sum(Gen_MWh_adj, na.rm = TRUE),
        CO2_tons = sum(CO2_tons, na.rm = TRUE),
        NOx_lbs = sum(NOx_lbs, na.rm = TRUE),
        SO2_lbs = sum(SO2_lbs, na.rm = TRUE),
        HI_mmBtu  = sum(HI_mmBtu, na.rm = TRUE)),
    by = .(Date, Hour)]

  final_results <- merge(dispatch_curve_results, fossil_agg, by = c("Date", "Hour"), all.x = TRUE)
  absent <- which(is.na(final_results$Old_Fossil_Fuels_adj_MWh))
  if (length(absent)) for (n in c("Old_Fossil_Fuels_adj_MWh","CO2_tons","NOx_lbs","SO2_lbs","HI_mmBtu"))
    set(final_results,i=absent,j=n,value=0)

  # 51. We use the storage and generation schedules from the same chronological calculation.
  stopifnot(nrow(plan)==nrow(final_results),
            max(abs(plan$old-final_results$Old_Fossil_Fuels_adj_MWh))<1e-6)
  final_results[, `:=`(
    Initial_New_Gas_MWh=New_Fossil_Fuel_MWh,
    Initial_Biomass_MWh=Biomass_MWh,
    Required_existing_MWh=plan$floor, Flexible_existing_MWh=plan$flex,
    Final_existing_request_MWh=plan$request, Scheduled_spot_used_MWh=plan$spot,
    Calibrated_Storage_status=plan$soc,
    Calibrated_Battery_charge_grid=plan$charge,
    Calibrated_Battery_discharge_grid=plan$discharge,
    New_Fossil_Fuel_MWh=plan$gas, Biomass_MWh=plan$bio)]
  final_results[, Biomass_curtailed_MWh := Biomass_available_MWh - Biomass_MWh]
  final_results[, Clean_MWh := Nonbiomass_Clean_MWh + Biomass_MWh]
  final_results[, surplus_clean_imp := Clean_MWh + Long_Term_Imports_HQ_MWh - Demand]
  final_results[, deficit_clean_imp := pmax(0,-surplus_clean_imp)]
  final_results[, deficit_final_supply := pmax(0,deficit_clean_imp-Required_existing_MWh)]
  nH2 <- nrow(final_results)
  # 52. We sum absolute hourly differences so opposite changes cannot cancel.
  final_results[, Battery_discharge_difference_MWh :=
                  abs(Battery_discharge_grid - Calibrated_Battery_discharge_grid)]

  if (any(final_results$Calibrated_Battery_charge_grid > 0 & final_results$Calibrated_Battery_discharge_grid > 0, na.rm = TRUE)) {
    stop("Calibrated: charging and discharging in the same hour detected; check guards.")
  }
  if (any(final_results$surplus_clean_imp > 0 & final_results$Calibrated_Battery_discharge_grid > 0, na.rm = TRUE)) {
    stop("Calibrated: discharged during surplus_clean_imp > 0; expected zero.")
  }

  # 53. We keep the long-term Québec contract fixed.
  gap <- with(final_results, Demand + Calibrated_Battery_charge_grid - Clean_MWh -
                Old_Fossil_Fuels_adj_MWh - New_Fossil_Fuel_MWh - Total_import_MWh -
                Calibrated_Battery_discharge_grid)

  # 54. We reduce each scheduled spot delivery by the same fraction during a surplus.
  spot <- with(final_results, Spot_Market_Imports_HQ_MWh + Import_NYISO_MWh + Import_NBSO_MWh)
  reduce_fraction <- numeric(nH2)
  available <- spot > 0
  reduce_fraction[available] <- pmax(0,1-plan$spot[available]/spot[available])
  stopifnot(all(plan$spot>=0 & plan$spot<=spot+1e-6),
            all(plan$spot >= spot-1e-6 | gap <= 1e-6))
  final_results[, `:=`(
    Reduced_Spot_HQ_Imports_MWh = Spot_Market_Imports_HQ_MWh * reduce_fraction,
    Reduced_NYISO_Imports_MWh   = Import_NYISO_MWh * reduce_fraction,
    Reduced_NBSO_Imports_MWh    = Import_NBSO_MWh * reduce_fraction
  )]
  final_results[, `:=`(
    Spot_Market_Imports_HQ_MWh = Spot_Market_Imports_HQ_MWh - Reduced_Spot_HQ_Imports_MWh,
    Import_NYISO_MWh = Import_NYISO_MWh - Reduced_NYISO_Imports_MWh,
    Import_NBSO_MWh  = Import_NBSO_MWh - Reduced_NBSO_Imports_MWh
  )]
  final_results[, Total_import_MWh := Long_Term_Imports_HQ_MWh + Spot_Market_Imports_HQ_MWh +
                  Import_NYISO_MWh + Import_NBSO_MWh]

  # 55. We divide any remaining shortfall in proportion to unused capacity up to 95% of each link.
  room_hq <- with(final_results, pmax(0, 0.95 * Spot_Market_Imports_HQ_MW - Spot_Market_Imports_HQ_MWh))
  room_ny <- with(final_results, pmax(0, 0.95 * Imports_NYISO_MW - Import_NYISO_MWh))
  room_nb <- with(final_results, pmax(0, 0.95 * Imports_NBSO_MW - Import_NBSO_MWh))
  room <- room_hq + room_ny + room_nb
  add_fraction <- numeric(nH2)
  short <- gap > 0 & room > 0
  add_fraction[short] <- pmin(1, gap[short] / room[short])
  final_results[, `:=`(
    Calibrated_Long_Term_Imports_HQ_MWh   = Long_Term_Imports_HQ_MWh,
    Calibrated_Spot_Market_Imports_HQ_MWh = Spot_Market_Imports_HQ_MWh + room_hq * add_fraction,
    Calibrated_Import_NYISO_MWh           = Import_NYISO_MWh + room_ny * add_fraction,
    Calibrated_Import_NBSO_MWh            = Import_NBSO_MWh + room_nb * add_fraction
  )]

  final_results[, Calibrated_Total_import_net_MWh :=
                  Calibrated_Long_Term_Imports_HQ_MWh + Calibrated_Spot_Market_Imports_HQ_MWh +
                  Calibrated_Import_NYISO_MWh + Calibrated_Import_NBSO_MWh]

  final_results[, Calibrated_Shortage_MWh := round(
    pmax(Demand + Calibrated_Battery_charge_grid - (Clean_MWh + Old_Fossil_Fuels_adj_MWh + New_Fossil_Fuel_MWh +
                     Calibrated_Total_import_net_MWh + Calibrated_Battery_discharge_grid), 0), 2)]

  final_results[, Calibrated_net_energy := (Clean_MWh + Old_Fossil_Fuels_adj_MWh + New_Fossil_Fuel_MWh +
                                              Calibrated_Total_import_net_MWh + Calibrated_Battery_discharge_grid) - Demand]
  final_results[, Calibrated_Curtailments_MWh := round(
    pmax(0, (Clean_MWh + Calibrated_Battery_discharge_grid + Old_Fossil_Fuels_adj_MWh +
               New_Fossil_Fuel_MWh + Calibrated_Total_import_net_MWh) - Demand - Calibrated_Battery_charge_grid), 2)]

  # 56. We report total excess supply after charging and import adjustments.
  final_results[, Final_Supply_Surplus_MWh := Calibrated_Curtailments_MWh]
  if (any(with(final_results, Final_Supply_Surplus_MWh > 0 &
               (New_Fossil_Fuel_MWh + Calibrated_Spot_Market_Imports_HQ_MWh +
                Calibrated_Import_NYISO_MWh + Calibrated_Import_NBSO_MWh > 1e-7))))
    stop("New gas or flexible imports remain during final surplus")
  if (any(final_results$Calibrated_Battery_discharge_grid > 1e-8 &
          final_results$Final_Supply_Surplus_MWh > 0.01))
    stop("Battery discharge coincides with final supply surplus")
  # 57. We subtract unmet demand from demand to obtain the energy actually served.
  final_results[, Balance_residual := round(
    (Clean_MWh + Calibrated_Total_import_net_MWh + Old_Fossil_Fuels_adj_MWh + New_Fossil_Fuel_MWh +
       Calibrated_Battery_discharge_grid) - (Demand + Calibrated_Battery_charge_grid +
                                               Calibrated_Curtailments_MWh - Calibrated_Shortage_MWh), 6)]

  return(final_results)
}

# 58. We compile the C routine once per run in a temporary directory.
compile_helper <- function(work) {
  cc <- Sys.getenv("CC","cc")
  lib <- file.path(work,paste0("reconcile",.Platform$dynlib.ext))
  flag <- if (Sys.info()[["sysname"]]=="Darwin") "-dynamiclib" else "-shared"
  args <- c("-O3","-std=c99","-fPIC",flag,shQuote(file.path(dispatch_dir,"reconcile.c")),"-lm","-o",shQuote(lib))
  if (system2(cc,args)!=0L) stop("Could not build reconcile.c. Set CC to a C99 compiler.")
  dyn.load(lib)
  lib
}

# 59. We verify each full stream against its saved checksum, then use the same hourly draws for all pathways.
make_draws <- function(sim, hours, units, work) {
  binary <- file.path(work,"draws.bin")
  run_python(r"(
import csv, hashlib, pathlib, sys
dispatch_dir, sim, n, out = pathlib.Path(sys.argv[1]), int(sys.argv[2]), int(sys.argv[3]), pathlib.Path(sys.argv[4])
sys.path.insert(0,str(dispatch_dir))
from streams import chunks
with (dispatch_dir / 'streams.csv').open() as f:
    row = next(r for r in csv.DictReader(f) if int(r['Simulation']) == sim)
raw = b''.join(chunks(sim))
if not 0 < n <= len(raw) == int(row['Positions']) or hashlib.sha256(raw).hexdigest() != row['SHA256']:
    raise ValueError('Stream differs from the stream manifest')
out.write_bytes(raw[:n])
)", rng_dir, as.integer(sim), as.integer(hours*(6L+units)), binary)
  read_draws(binary,hours,units)
}

# 60. We check storage limits and dispatch priority.
check_physics <- function(h) {
  eta <- sqrt(cfg$rt_eff)
  nominal <- h$Storage_MW*8
  power <- nominal/8
  if ("Inverter_MW" %in% names(h)) power <- pmax(0,pmin(power,h$Inverter_MW,na.rm=TRUE))
  stopifnot(all(is.finite(power)), all(abs(h$battery_power_limit-power)<1e-7))
  for (prefix in c("","Calibrated_")) {
    c_in <- h[[paste0(prefix,"Battery_charge_grid")]]
    d_out <- h[[paste0(prefix,"Battery_discharge_grid")]]
    s <- h[[paste0(prefix,"Storage_status")]]
    expect <- pmin(nominal,shift(s,fill=0))+eta*c_in-d_out/eta
    stopifnot(length(s)==nrow(h),length(c_in)==nrow(h),length(d_out)==nrow(h),
              all(is.finite(s)),all(is.finite(c_in)),all(is.finite(d_out)),
              all(s>=-1e-7 & s<=nominal+1e-7),all(c_in>=0 & d_out>=0),
              all(c_in<=power+1e-7 & d_out<=power+1e-7),!any(c_in>0 & d_out>0),
              all(abs(s-expect)<1e-6))
  }
  bal <- with(h, Clean_MWh+Calibrated_Total_import_net_MWh+Old_Fossil_Fuels_adj_MWh+
                New_Fossil_Fuel_MWh+Calibrated_Battery_discharge_grid+Calibrated_Shortage_MWh-
                Demand-Calibrated_Battery_charge_grid-Calibrated_Curtailments_MWh)
  stopifnot(all(is.finite(bal)),max(abs(bal))<=0.005001, max(abs(h$Balance_residual))<=0.005001)
}
# 3. We reconstruct both schedules from the incoming state of charge and each resource limit.
check_priority <- function(d,h,cf) {
  eta <- sqrt(cfg$rt_eff)
  stopifnot(length(cf)==1L,abs(cf-0.85)<1e-10,all(h$Date==d$Date),all(h$Hour==d$Hour))
  net <- with(d,Demand - Nonbiomass_Clean_MWh - Long_Term_Imports_HQ_MWh)
  schedule <- with(d, Spot_Market_Imports_HQ_MWh+Import_NYISO_MWh+Import_NBSO_MWh)
  cap <- d$Storage_MW * cfg$duration_hours
  power <- d$battery_power_limit
  for (final in c(FALSE,TRUE)) {
    fixed <- if (final) h$Required_existing_MWh else 0
    prev <- shift(if (final) h$Calibrated_Storage_status else d$Storage_status,fill=0.0)
    before <- pmin(cap,prev)
    residual <- pmax(0,net-fixed)
    bio <- pmin(d$Biomass_available_MWh,residual)
    residual <- residual-bio
    discharge <- pmin(residual,power,before*eta)
    charge <- pmin(pmax(0,-net),power,(cap-before)/eta)
    residual <- residual-discharge
    gas <- pmin(residual,d$New_NG_MW*cf)
    residual <- residual-gas
    spot <- pmin(residual,schedule)
    call <- pmin(pmax(0,d$Old_Fossil_Fuels_hr_max_MWh-fixed),residual-spot)
    if (final) {
      delivered <- with(h, Calibrated_Total_import_net_MWh-Calibrated_Long_Term_Imports_HQ_MWh)
      emergency <- pmin(pmax(0, residual-spot-h$Flexible_existing_MWh),
                       pmax(0, d$Total_import_max_MWh-d$Total_import_MWh))
      stopifnot(all(abs(h$Biomass_MWh-bio)<1e-6),
                all(abs(h$Calibrated_Battery_discharge_grid-discharge)<1e-6),
                all(abs(h$Calibrated_Battery_charge_grid-charge)<1e-6),
                all(abs(h$New_Fossil_Fuel_MWh-gas)<1e-6),
                all(abs(h$Scheduled_spot_used_MWh-spot)<1e-6),
                all(abs(delivered-spot-emergency)<1e-6),
                all(abs(h$Final_existing_request_MWh-fixed-call)<1e-6),
                all(h$Flexible_existing_MWh>=0 & h$Flexible_existing_MWh<=call+1e-6),
                all(abs(h$Old_Fossil_Fuels_adj_MWh-fixed-h$Flexible_existing_MWh)<1e-6),
                all(h$Calibrated_Storage_status>=d$Storage_status-1e-6))
    } else {
      stopifnot(all(abs(d$Biomass_MWh-bio)<1e-6),
                all(abs(d$Battery_discharge_grid-discharge)<1e-6),
                all(abs(d$Battery_charge_grid-charge)<1e-6),
                all(abs(d$New_Fossil_Fuel_MWh-gas)<1e-6),
                all(abs(d$Initial_scheduled_spot_MWh-spot)<1e-6),
                all(abs(d$Old_Fossil_Fuels_net_MWh-call)<1e-6))
    }
  }
}

write_annual <- function(h,f,inputs,out,append,stream) {
  f[,Year := lubridate::year(Date)]
  # 12. We sum hourly flows and retain one power rating for each year.
  key <- c("Simulation","Pathway","Year")
  flux <- grep("_MWh$|_grid$|^CO2_tons$|^NOx_lbs$|^SO2_lbs$|^HI_mmBtu$",names(h),value=TRUE)
  caps <- unique(c(grep("_MW$",names(h),value=TRUE),"battery_power_limit"))
  for (n in c(flux,caps)) stopifnot(all(is.finite(h[[n]])))
  annual <- h[,lapply(.SD,sum),by=key,.SDcols=flux]
  power <- h[,lapply(.SD,function(v) {
    if (uniqueN(v)!=1L) stop("Power rating changes within one year")
    v[1]
  }),by=key,.SDcols=caps]
  # 13. We record the single weather year selected for each model year.
  year_check <- h[,.(count=uniqueN(WeatherYear), source_year=WeatherYear[1L], hours=.N),by=Year]
  stopifnot(all(year_check$count==1L), sum(year_check$hours)==nrow(h))
  if(nrow(h)==227904L) stopifnot(nrow(year_check)==26L,
      all(leap_year(year_check$Year)==leap_year(year_check$source_year)),
      all(year_check$hours==ifelse(leap_year(year_check$Year),8784L,8760L)))
  extra <- h[,.(WeatherYear=WeatherYear[1L],Demand=sum(Demand),Hours_present=.N,Shortage_hours=sum(Calibrated_Shortage_MWh>0),
                Peak_balance_error=max(abs(Balance_residual)),Peak_SOC_MWh=max(Calibrated_Storage_status),
                Nominal_MWh=first(Storage_MW)*cfg$duration_hours,
                Wind_solar_excess_MWh=sum(pmax(0,Solar_MWh+Onshore_MWh+Offshore_MWh-Demand-Calibrated_Battery_charge_grid)),
                Contracted_imports_in_surplus_hours_MWh=sum(Calibrated_Long_Term_Imports_HQ_MWh[Final_Supply_Surplus_MWh>0]),
                Surplus_hours=sum(Final_Supply_Surplus_MWh>0)),by=key]
  annual <- merge(merge(annual,power,by=key),extra,by=key)
  for (n in grep("_MWh$",flux,value=TRUE)) set(annual,j=sub("_MWh$","_TWh",n),value=annual[[n]]/1e6)
  stopifnot(sum(annual$Hours_present)==nrow(h))
  shortage <- annual[,.(Simulation,Pathway,Year,Unmet_Demand_total_MWh=Calibrated_Shortage_MWh,
                          Unmet_Demand_USD_total=Calibrated_Shortage_MWh*cfg$unmet_usd_per_mwh)]
  meta <- inputs$Fossil_Fuels_NPC[,.(Facility_Unit.ID,Proxy_profile,State,Fuel_type_1=Primary_Fuel_Type,Fuel_type_2=Secondary_Fuel_Type,
                                     latitude=Latitude,longitude=Longitude,Ramp_hr=Ramp,Fossil.NPC_MW=Estimated_NameplateCapacity_MW)]
  facility <- f[,.(total_generation_GWh=sum(Gen_MWh_adj)/1000,total_CO2_tons=sum(CO2_tons),
                   total_NOx_lbs=sum(NOx_lbs),total_SO2_lbs=sum(SO2_lbs),total_HI_mmBtu=sum(HI_mmBtu),
                   Hours_present=.N),by=.(Facility_Unit.ID,Simulation,Pathway,Year)]
  facility <- merge(facility,meta,by="Facility_Unit.ID",all.x=TRUE)
  coverage <- h[,.(Hours=.N,Peak_balance_error=max(abs(Balance_residual)),
                   Supply_surplus_MWh=sum(Final_Supply_Surplus_MWh),
                   Unserved_MWh=sum(Calibrated_Shortage_MWh)),by=.(Simulation,Pathway)]
  audit <- coverage[,.(Simulation,Pathway)]
  audit[,Stream := stream]
  save_rows <- function(x,name) fwrite(x,file.path(out,name),append=append)
  save_rows(annual,"Yearly_Results.csv")
  save_rows(facility,"Yearly_Facility_Level_Results.csv")
  save_rows(shortage,"Yearly_Results_Shortages.csv")
  save_rows(coverage,"Coverage_and_accounting.csv")
  save_rows(audit,"paired_streams.csv")
}

dispatch_local <- function() {
  started <- Sys.time()
  stopifnot(length(pathways)>0L, !anyDuplicated(pathways), all(pathways %in% c("A","B1","B2","B3","C1","C2","C3","D")),
            length(sim_ids)>0L, is.numeric(sim_ids), all(sim_ids %in% 1:1000), !anyDuplicated(sim_ids),
            length(local_test_hours)==1L, is.numeric(local_test_hours), local_test_hours %in% 0:227904)
  old_threads <- setDTthreads(as.integer(Sys.getenv("PHASED_THREADS","4")))
  on.exit(setDTthreads(old_threads))
  files <- vapply(names(input_paths),resolve_input,character(1))
  if (anyNA(files)) stop("Missing inputs: ", paste(names(files)[is.na(files)],collapse=", "),
                         ". Set PHASED_DATA_ROOT to the folder containing these files.")
  work <- tempfile("phased_")
  stopifnot(dir.create(work))
  on.exit(unlink(work,recursive=TRUE),add=TRUE,after=FALSE)
  # 61. We link the inputs into one temporary folder so the loader can read the data without copying large files.
  if (!all(file.symlink(unname(files), file.path(work,names(files))))) stop("Cannot stage local inputs")
  lib <- compile_helper(work)
  on.exit(dyn.unload(lib),add=TRUE,after=FALSE)
  stopifnot(is.loaded("phased_dispatch"))
  inputs <- load_dispatch_inputs(work)
  stopifnot(all(pathways %in% inputs$Hourly_Installed_Capacity$Pathway))
  demand <- inputs$Demand_data[as.Date(Date) >= as.Date("2025-01-01") & as.Date(Date) < as.Date("2051-01-01")]
  setorder(demand,Date,Hour)
  hours <- if (local_test_hours>0L) as.integer(local_test_hours) else 227904L
  if (nrow(demand)<hours) stop("Insufficient demand rows for requested local run")
  inputs$Demand_data <- head(demand,hours)
  ticks <- as.numeric(as.Date(inputs$Demand_data$Date)-as.Date("2025-01-01"))*24 + inputs$Demand_data$Hour
  stopifnot(all(ticks==seq_len(hours)))
  units <- nrow(inputs$Fossil_Fuels_NPC)
  stopifnot(units==118L)
  out <- getOption("phased.local_output", file.path(dirname(proj_root),"Results","PHASED","Local",paste0("hourly_",hours,"h_",format(started,"%Y%m%d_%H%M%S"))))
  if (full_run) {
    out <- file.path(dirname(proj_root),"Results","PHASED","Full_1000_05","Final")
    if (dir.exists(out)) stop("Full dispatch results already exist at ",out)
  }
  if (!dir.create(out,recursive=TRUE,showWarnings=FALSE))
    stop("Choose a new writable output directory. Previous results will not be overwritten.")
  cat("Reconciled dispatch:",hours,"hours per simulation and pathway. Output:",out,"\n")

  run_pair <- function(model,sim,pathway) {
    cat("Running simulation",sim,"pathway",pathway,"\n")
    d <- model$dispatch_curve(sim,pathway)
    stopifnot(nrow(d)==hours, all(d$Date==inputs$Demand_data$Date), all(d$Hour==inputs$Demand_data$Hour))
    joint <- model$dispatch_curve_adjustments(d)
    f <- joint$facility
    h <- model$dispatch_curve_calibrations(d,f,joint$plan)
    check_priority(d,h,unique(inputs$New_Fossil_Fuels_NPC$CF))
    check_physics(h)
    for (field in c("Gen_MWh_adj","CO2_tons","NOx_lbs","SO2_lbs","HI_mmBtu")) {
      values <- f[[field]]
      if (any(!is.finite(values) | values<0)) stop("Invalid facility output: ",field)
    }
    f[, `:=`(Simulation=sim, Pathway=pathway)]
    list(hourly=h,facility=f)
  }

  # 62. We write each simulation and pathway separately to limit memory use for unit histories.
  hourly_csv <- file.path(out,"Hourly_Results_NE.csv")
  facility_csv <- file.path(out,"Facility_Level_Results.csv")
  diagnostic <- list()
  facility_rows <- 0
  unit_ids <- character()
  streams <- fread(file=file.path(dispatch_dir,"streams.csv"))
  saved <- FALSE
  # We keep hourly B1 data for Figure 4 and summarize long runs before the next pathway.
  compact <- full_run || isTRUE(getOption("phased.annual_only",FALSE))
  for (sim in sim_ids) {
    draws <- make_draws(sim,hours,units,work)
    if (full_run) {
      # We record the observed 125-hour match rate for each stream position.
      offsets <- draw_offsets(hours,units,draws)
      rates <- vapply(seq_len(6L+units),function(j) {
        x <- draws[offsets+j]
        mean(x[-seq_len(125L)] == head(x,-125L))
      },numeric(1))
      stopifnot(max(rates)<0.10)
      audit <- data.table(Position=seq_along(rates),Series=c("WeatherCandidate","Reserved2","Reserved3",
              "ImpHQ","ImpNYISO","ImpNBSO",as.character(inputs$Fossil_Fuels_NPC$Facility_Unit.ID)),MatchRate125=rates)
      fwrite(audit,file.path(out,sprintf("draw_%04d.csv",sim)))
    }
    model <- bind_dispatch(inputs,sim,draws)
    for (pathway in pathways) {
      pair <- run_pair(model,sim,pathway)
      write_annual(pair$hourly,pair$facility,inputs,out,saved,streams[Simulation==sim,SHA256])
      if (sim==1L && pathway=="B1" && hours==227904L)
        fwrite(pair$hourly,file.path(out,"B1_simulation_1_hourly.csv"))
      if (!compact) {
        fwrite(pair$hourly,hourly_csv,append=saved)
        fwrite(pair$facility,facility_csv,append=saved)
      }
      saved <- TRUE
      if (compact) { rm(pair); next }
      facility_rows <- facility_rows+nrow(pair$facility)
      unit_ids <- union(unit_ids, unique(pair$facility$Facility_Unit.ID))
      diagnostic[[length(diagnostic)+1L]] <- pair$hourly[,.(Simulation,Pathway,Solar_MWh,Onshore_MWh,
        Offshore_MWh,Demand,CO2_tons,Calibrated_Storage_status,Balance_residual)]
      rm(pair)
    }
  }
  if (full_run) {
    run_python(r"(
import pathlib,sys
sys.path.insert(0,sys.argv[1])
from streams import finish
finish(pathlib.Path(sys.argv[2]))
)", dispatch_dir,out)
    return(invisible(out))
  }
  if (compact) return(invisible(out))
  h <- rbindlist(diagnostic)
  diagnostics(h,out)
  spatial(inputs,unit_ids,out)
  write_manifest(started,files,out,h,facility_rows)
  invisible(out)
}

diagnostics <- function(h,out) {
  # 64. We calculate hourly correlations among the main drivers.
  cols <- c("Solar_MWh","Onshore_MWh","Offshore_MWh","Demand")
  cm <- cor(h[,..cols],use="pairwise.complete.obs")
  fwrite(data.table(variable=rownames(cm),as.data.table(cm)),file.path(out,"correlations_hourly.csv"))

  # 65. We plot fossil CO2 emissions and battery state of charge.
  fig <- file.path(out,"emissions_and_soc.png")
  png(fig, width=1600, height=1000, res=150)
  on.exit(dev.off())
  par(mfrow=c(2,1), mar=c(4,4,2,1), cex=1.1)
  groups <- split(h,by=c("Pathway","Simulation"))
  colors <- rainbow(length(groups))
  panel <- function(field,unit,title) {
    plot(NA,xlim=c(1,nrow(groups[[1L]])),ylim=range(h[[field]],finite=TRUE),
         xlab="Hour index",ylab=unit,main=title)
    for (i in seq_along(groups)) lines(groups[[i]][[field]],col=colors[i])
  }
  panel("CO2_tons","CO2 (short tons)","(a) Existing-fossil CO2 by pathway")
  legend("topright",legend=names(groups),col=colors,lty=1,bty="n",cex=0.9)
  panel("Calibrated_Storage_status","SOC (MWh)","(b) Storage state of charge")
}

spatial <- function(inputs,unit_ids,out) {
  if ("Zone" %in% names(inputs$Hourly_Installed_Capacity)) {
    zlist <- unique(inputs$Hourly_Installed_Capacity[Year>=2025 & Pathway %in% pathways,.(Pathway,Zone)])
    fwrite(zlist,file.path(out,"zones_list.csv"))
  }
  cols <- intersect(c("Facility_Unit.ID","State","Latitude","Longitude"),names(inputs$Fossil_Fuels_NPC))
  if (length(cols)>1L) fwrite(inputs$Fossil_Fuels_NPC[Facility_Unit.ID %in% unit_ids,..cols],
                             file.path(out,"facility_locations.csv"))
}

# 66. We hash input, code and output files in 1 MiB blocks to limit memory use.
write_manifest <- function(started,files,out,h,facility_rows) {
  stopifnot(file.exists(file.path(out,"emissions_and_soc.png")))
  run_python(r"(
import hashlib, json, pathlib, sys, datetime
root = pathlib.Path(sys.argv[1])
script = pathlib.Path(sys.argv[13])
dispatch_dir = script.parent
rng = script.parent
cfg = json.loads((dispatch_dir/'run.json').read_text())
def info(path):
    h = hashlib.sha256()
    with path.open('rb') as f:
        for block in iter(lambda: f.read(1048576), b''):
            h.update(block)
    return dict(path=str(path.resolve()),size_bytes=path.stat().st_size,sha256=h.hexdigest())
code = ['reconcile.c','run.json']
manifest = dict(version='PHASED',dispatch_resolution='hourly',campaign=cfg['run'], proxy_profiles=cfg['proxy_profiles'],
    retirement_timing=sys.argv[14],gas_priority=cfg['gas_priority'],
    reconciliation=cfg['reconciliation'],weather_clock='EPT',
    weather_sampling='One leap-matched joint profile per model year, stream position 1',
    finished_at=datetime.datetime.now().astimezone().isoformat(), started_at=sys.argv[2],
    requested_hours=int(sys.argv[3]),partial_horizon=0<int(sys.argv[3])<227904,
    regional_rows=int(sys.argv[4]),facility_rows=int(sys.argv[5]),peak_balance_error=float(sys.argv[6]),
    pathways=sys.argv[7].split(','),simulations=list(map(int,sys.argv[8].split(','))),
    R=sys.argv[9],threads=int(sys.argv[10]),
    battery_settings=dict(rt_eff=float(sys.argv[11]),duration_hours=float(sys.argv[12]),
                          storage_units='MW',energy_units='MWh'),
    stream='SHAKE256 verified against streams.csv before selecting the hourly prefix',
    code=[info(script), info(rng/'streams.py'), info(rng/'streams.csv')] + [info(dispatch_dir / name) for name in code],
    inputs=[info(pathlib.Path(p)) for p in sys.argv[15:]],
    outputs=[info(p) for p in sorted(root.iterdir()) if p.is_file()])
with (root/'run_manifest.json').open('x') as f:
    json.dump(manifest,f,indent=2,allow_nan=False)
)", out, format(started,"%Y-%m-%dT%H:%M:%S%z"), as.integer(local_test_hours), nrow(h), format(facility_rows,scientific=FALSE),
    max(abs(h$Balance_residual)), paste(pathways,collapse=","), paste(sim_ids,collapse=","),
    R.version.string, getDTthreads(), cfg$rt_eff, cfg$duration_hours, script, cfg$retirement_timing, unname(files))
  cat("Wrote manifest:",file.path(out,"run_manifest.json"),"\n")
}

# 67. We run dispatch when this script is called directly or sourced.
if (!isTRUE(getOption("phased.functions_only", FALSE))) local_output_dir <- dispatch_local()
