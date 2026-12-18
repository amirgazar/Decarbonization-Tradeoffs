# 1. We verify the bundled proxy data and production indices from the validation directory.
options(phased.functions_only=TRUE)
source("../5 Dispatch Curve/dispatch_curve_base_v2.R")
source("build_helper.R")
compile_helper()
setDTthreads(2L)
base <- "../2 Generation/2 Fossil Generation/1 Existing Fossil Fuels"
files <- file.path(base,"1 Fossil Fuels Facilities Data")
fpath <- file.path(files,"Fossil_Fuel_Facilities_Data.csv")
fleet <- fread(file=fpath)[Retirement_year>=2025]
fleet[,Ramp:=ceiling(Ramp)]
fleet[,Ramp_MWh:=Estimated_NameplateCapacity_MW/Ramp]
original <- copy(fleet)
proxy <- readRDS("../2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/2 Fossil Fuels Generation and Emissions/Fossil_proxy_profiles.rds")
ids <- fleet[is.na(min_gen_MW),Facility_Unit.ID]
fields <- paste0("Gen_",1:99)
x <- as.data.table(proxy$profiles)
audit <- as.data.table(proxy$slots)
stopifnot(length(ids)==8L, nrow(x)==8L*8784L, nrow(audit)==nrow(x),
          all(audit$N>=2L),all(x$Facility_Unit.ID==audit$Facility_Unit.ID),
          all(x$DayLabel==audit$DayLabel), all(x$Hour==audit$Hour),
          nrow(audit[Method=="Penny Lane diesel peers"])==4368L*3L)
# 2. We include one known hour per native unit to confirm which units lack profiles.
native <- data.table(DayLabel=1L,Hour=1L,Facility_Unit.ID=fleet[!is.na(min_gen_MW),Facility_Unit.ID])
for (field in fields) set(native,j=field,value=0.0)
limits <- fread(file=file.path(base,"2 Fossil Fuels Generation and Emissions/Fossil_Fuel_hr_maxmin.csv"))
setorder(limits,Date,Hour)
raw_limits <- copy(limits)
stopifnot(identical(cfg$retirement_timing,"end_of_year_BC"))
align_retirement_limits(limits,fleet$Retirement_year)
prior <- copy(limits)
# 3. We check native B and C limits against the starting fleet in 2025 and the previous
# January retirement schedule thereafter. We keep the original A and D limits.
yrs <- year(limits$Date)
for (measure in c("min","max")) {
  ad <- paste0(measure,"_gen_hr_no_retirement_MW")
  bc <- paste0(measure,"_gen_hr_retirement_MW")
  stopifnot(identical(limits[[ad]],raw_limits[[ad]]))
  for (yr in 2025:2050) {
    expected <- if (yr==2025L) raw_limits[[ad]][yrs==yr] else
      raw_limits[[bc]][yrs==yr-1L & raw_limits$DayLabel<=365L]
    stopifnot(length(expected)==8760L)
    # 4. We interpolate December 31 of a leap year within that same fleet.
    if (leap_year(yr)) expected <- c(expected,(tail(expected,24L)+head(expected,24L))/2)
    actual <- limits[[bc]][yrs==yr]
    stopifnot(length(actual)==length(expected),max(abs(actual-expected))<1e-7)
  }
}
hash <- unname(tools::md5sum(fpath))
all_profiles <- attach_proxy_profiles(fleet,native,limits,proxy,hash)
stopifnot(identical(fleet$Facility_Unit.ID,original$Facility_Unit.ID),
          identical(original$Ramp_MWh,fleet$Ramp_MWh),
          all(fleet[Proxy_profile==TRUE,min_gen_MW]==0),
          all(fleet[Proxy_profile==TRUE,max_gen_MW==Estimated_NameplateCapacity_MW]),
          all(fleet[Proxy_profile==FALSE,min_gen_MW]==original[!is.na(min_gen_MW),min_gen_MW]),
          inherits(try(attach_proxy_profiles(copy(original),all_profiles,copy(prior),proxy,hash),silent=TRUE),"try-error"))
# 5. We verify how much capacity the eight units add in each modeled hour.
mx <- dcast(x,DayLabel+Hour~Facility_Unit.ID,value.var="Gen_99")
setorder(mx,DayLabel,Hour)
mat <- as.matrix(mx[,..ids])
for (yr in 2025:2050) {
  idx <- which(yrs==yr)
  loc <- (limits$DayLabel[idx]-1L)*24L+limits$Hour[idx]
  ok <- fleet$Retirement_year[match(ids,fleet$Facility_Unit.ID)]>=yr
  actual_ad <- limits$max_gen_hr_no_retirement_MW[idx]-prior$max_gen_hr_no_retirement_MW[idx]
  actual_bc <- limits$max_gen_hr_retirement_MW[idx]-prior$max_gen_hr_retirement_MW[idx]
  stopifnot(max(abs(actual_ad-rowSums(mat[loc,,drop=FALSE])))<1e-7,
            max(abs(actual_bc-rowSums(mat[loc,ok,drop=FALSE])))<1e-7)
}
# 6. We check each unit-specific set of percentile positions across a leap year under high residual demand.
e <- new.env(parent=globalenv())
e$Fossil_Fuels_NPC <- fleet
e$New_Fossil_Fuels_NPC <- data.table(CF=.85)
e$Fossil_Fuels_Gen <- all_profiles
e$Operating_emission_models <- readRDS(file.path(files,"Operating_emission_models.rds"))
source("../5 Dispatch Curve/Operating emission models.R",local=e)
dates <- rep(seq(as.Date("2028-01-01"),as.Date("2028-12-31"),by="day"),each=24L)
results <- data.table(Date=dates,DayLabel=yday(dates),Hour=rep(1:24,366),Pathway="A",Simulation=1L,
                      Old_Fossil_Fuels_net_MWh=50000, Old_Fossil_Fuels_hr_max_MWh=50000,
                      Demand=50000, Nonbiomass_Clean_MWh=0, Long_Term_Imports_HQ_MWh=0,
                      Biomass_available_MWh=0, Storage_MW=0, battery_power_limit=0, New_NG_MW=0,
                      Spot_Market_Imports_HQ_MWh=0, Import_NYISO_MWh=0, Import_NBSO_MWh=0)
draws <- as.integer((seq_len(8784L*124L)*17L)%%99L+1L)
model <- bind_dispatch(e,1L,draws)
out <- model$dispatch_curve_adjustments(results)$facility
z <- out[Proxy_profile_available==TRUE]
stopifnot(nrow(z)==70272L, !any(z$Historical_profile_available),
          all(z$Gen_MWh_adj<=fleet$Estimated_NameplateCapacity_MW[match(z$Facility_Unit.ID,fleet$Facility_Unit.ID)]+1e-7),
          all(z[,sum(Gen_MWh_adj),by=Facility_Unit.ID]$V1>0))
for (id in ids) {
  a <- z[Facility_Unit.ID==id][order(Date,Hour)]
  b <- x[Facility_Unit.ID==id][order(DayLabel,Hour)]
  percentile <- draws[(0:8783)*124+6+match(id,fleet$Facility_Unit.ID)]
  expected <- as.matrix(b[,..fields])[cbind(1:8784,percentile)]
  stopifnot(max(abs(a$Gen_MWh_used-expected))<1e-8,all(is.finite(a$CO2_tons)),
            all(abs(a$HI_mmBtu-a$Gen_MWh_adj*a$HI_mmBtu_per_MWh)<1e-8))
}

# 7. We supply every native unit with a profile on both sides of midnight so a missing
# profile cannot mask a retirement. We use the bundled profiles for the eight proxies.
e$Fossil_Fuels_Gen <- rbindlist(list(native,
  copy(native)[,`:=`(DayLabel=365L,Hour=24L)],
  copy(native)[,`:=`(DayLabel=366L,Hour=24L)],
  x[(DayLabel==1L & Hour==1L) | (DayLabel %in% c(365L,366L) & Hour==24L)]),use.names=TRUE)
for (yr in c(2025L,2026L,2027L,2028L,2030L,2037L,2048L)) {
  days <- as.Date(sprintf("%d-12-31",yr))+0:1
  stopifnot(any(fleet$Retirement_year==yr))
  for (p in c("B1","C1","A","D")) {
    window <- copy(results[1:2])
    window[,`:=`(Date=days,DayLabel=yday(days),Hour=c(24L,1L),Pathway=p)]
    units <- model$dispatch_curve_adjustments(window)$facility
    for (day in seq_along(days)) {
      expected <- if (p %in% c("A","D")) fleet$Facility_Unit.ID else
        fleet[Retirement_year>=year(days[day]),Facility_Unit.ID]
      present <- units[Date==days[day]]
      stopifnot(nrow(present)==length(expected),setequal(present$Facility_Unit.ID,expected),
                setequal(present[Proxy_profile_available==TRUE,Facility_Unit.ID],intersect(expected,ids)))
    }
  }
}
cat("PASS: 70,272 proxy rows, 227,904 hourly limits, year-end retirements in B and C, unchanged A and D fleets, emissions and duplicate rejection.\n")
