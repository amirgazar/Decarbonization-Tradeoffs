# 1. We run this check from the validation directory with Rscript --vanilla check_integration.R.
# 2. We use synthetic profiles for the 110 native units to test software behavior only.
suppressPackageStartupMessages({library(data.table); library(lubridate)})
args <- commandArgs(TRUE)
hours <- if (length(args)) as.integer(args[1]) else 1488L
stopifnot(length(args)<=1L, is.finite(hours), hours%%48L==0L, hours>=1488L, hours<=8640L)
setDTthreads(2L)
sim <- 4L
start <- as.Date("2050-01-01")-hours%/%48L
options(phased.functions_only=TRUE)
source("../5 Dispatch Curve/dispatch_curve_base_v2.R")
source("build_helper.R")
compile_helper()

root <- tempfile("ci_inputs_")
dir.create(root)
source_files <- c(list.files("../2 Generation",pattern="(Data.csv|hr_maxmin.csv|models.rds)$",
                             recursive=TRUE,full.names=TRUE),
                  "../5 Dispatch Curve/Operating emission models.R",
                  "../1 Demand/1 Hourly Demand/demand_data.csv","../3 Imports/1 Imports CF/Imports_CF.csv",
                  "../2 Generation/1 Clean Generation/1 Wind and Solar/1 Wind and Solar CF/ISONE_joint_renewable_CF_2000-2023_EPT.csv","../2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/2 Fossil Fuels Generation and Emissions/Fossil_proxy_profiles.rds")
for (name in c("Fossil_Fuel_Facilities_Data.csv","SMR_Facility_Data.csv","CleanBaseload_Facility_Data.csv",
               "New_Fossil_Fuel_Facilities_Data.csv","Fossil_Fuel_hr_maxmin.csv","Operating emission models.R",
               "Operating_emission_models.rds","demand_data.csv","Imports_CF.csv",
               "ISONE_joint_renewable_CF_2000-2023_EPT.csv","Fossil_proxy_profiles.rds")) {
  path <- source_files[basename(source_files)==name]
  stopifnot(length(path)==1L, file.symlink(normalizePath(path,mustWork=TRUE),file.path(root,name)))
}
fleet <- fread(file=file.path(root,"Fossil_Fuel_Facilities_Data.csv"))[Retirement_year>=2025L]
native <- fleet[is.finite(max_gen_MW)]
stopifnot(nrow(fleet)==118L, nrow(native)==110L, !anyDuplicated(fleet$Facility_Unit.ID))
k=seq_len(hours)-1L
dates=start+k%/%24L
calendar=data.table(Date=dates,Hour=k%%24L+1L,DayLabel=yday(dates),Year=year(dates))
cap <- fread(file="Capacity_B1_D.csv")
cap=cap[calendar,on="Year",allow.cartesian=TRUE]
fwrite(cap,file.path(root,"Hourly_Installed_Capacity.csv"))
t=rep(k,each=nrow(native))
u=rep(seq_len(nrow(native)),times=hours)
keep=(t*7L+u*3L)%%13L>1L & (t+u*17L)%%89L>5L
t=t[keep]
u=u[keep]
x=data.table(DayLabel=calendar$DayLabel[t+1L],Hour=calendar$Hour[t+1L],
             Facility_Unit.ID=native$Facility_Unit.ID[u])
shift_pct=((u+t)%%11L)-5L
for(i in 1:99) set(x,j=paste0("Gen_",i),value=round(native$max_gen_MW[u]*pmax(0,i+shift_pct)/100,2))
fwrite(x,file.path(root,"Fossil_Fuel_Generation_Emissions.csv"))
rm(x)

off <- as.integer(start-as.Date("2025-01-01"))*24L*124L
code <- paste0("import sys,hashlib,csv; sys.path.insert(0,'../5 Dispatch Curve'); from streams import chunks; ",
  "raw=b''.join(chunks(",sim,")); ",
  "ref=list(csv.DictReader(open('../5 Dispatch Curve/streams.csv')))[",sim-1L,"]; ",
  "assert hashlib.sha256(raw).hexdigest()==ref['SHA256']; ",
  "sys.stdout.buffer.write(raw[",off,":",off+hours*124L,"])")
stream <- file.path(root,"draws.bin")
stopifnot(system2("python3",c("-B","-c",shQuote(code)),stdout=stream)==0L)
inputs <- load_dispatch_inputs(root)
stopifnot(identical(cfg$retirement_timing,"end_of_year_BC"))
draws <- read_draws(stream,hours,118L)
# 3. We use January's weather draw for 2049 because the test starts partway through the year.
hoursByYr <- fread(file="../5 Dispatch Curve/Weather_years_1_10.csv")[Simulation==sim & Year %in% calendar$Year]
draws[1] <- hoursByYr[Year==2049,IndexValue]
model <- bind_dispatch(inputs,sim,draws)
meta <- inputs$Fossil_Fuels_NPC

tol=1e-6
num=function(x,y,txt) {
 stopifnot(length(x)>0L,length(x)==length(y))
 err=max(abs(x-y))
 if(!is.finite(err)||err>tol) stop(txt,". Max error ",err," under ",deparse(substitute(x)))
}
checks=function(p,d,f,h) {
  stopifnot(nrow(h)==hours,nrow(d)==hours,all(h$Date==calendar$Date),all(h$Hour==calendar$Hour),
    all(h$WeatherYear==hoursByYr$WeatherYear[match(h$Year,hoursByYr$Year)]),
    any(f$Proxy_profile_available),any(!f$Profile_or_ramp_eligible),any(is.na(f$Gen_MWh_used)))
  same=f[,.(unit_years=length(unique(year(Date))),ramp_change=max(abs(diff(Gen_MWh_adj))),
    ok=all(diff(as.numeric(Date)*24+Hour)==1)),by=Facility_Unit.ID]
  j=match(same$Facility_Unit.ID,meta$Facility_Unit.ID)
  stopifnot(all(same$ok),all(same$ramp_change<=meta$Ramp_MWh[j]+tol))
  # 4. We verify that B1 retains the three units retiring in 2050 throughout the test window.
  # 5. We check D against the entire starting fleet and verify which hourly limit each pathway uses.
  for (yr in 2049:2050) {
    expected <- if (p=="D") meta$Facility_Unit.ID else meta[Retirement_year>=yr,Facility_Unit.ID]
    present <- unique(f[year(Date)==yr,Facility_Unit.ID])
    stopifnot(setequal(present,expected))
  }
  stopifnot(sum(meta$Retirement_year[j]==2050L & same$unit_years==2L)==3L)
  ceilings <- inputs$Fossil_Fuels_hr_maxmin[calendar,on=.(Date,Hour)]
  num(d$Old_Fossil_Fuels_hr_max_MWh,
      if (p=="D") ceilings$max_gen_hr_no_retirement_MW else ceilings$max_gen_hr_retirement_MW,
      "hourly fleet limit")
  j=match(f$Facility_Unit.ID,meta$Facility_Unit.ID)
  stopifnot(all(f$Gen_MWh_adj<=meta$max_gen_MW[j]+tol),all(f$Gen_MWh_adj>=-tol),
    all(f$Profile_or_ramp_eligible | f$Gen_MWh_adj==0),
    all(!f$Profile_or_ramp_eligible | f$Gen_MWh_adj>=meta$min_gen_MW[j]-tol))
  for (nm in c("CO2_tons","NOx_lbs","SO2_lbs","HI_mmBtu")) stopifnot(all(is.finite(f[[nm]]) & f[[nm]]>=0))
  for (nm in list(c("CO2_tons","CO2_ton_per_MWh"),c("NOx_lbs","NOx_lb_per_MWh"),c("SO2_lbs","SO2_lb_per_MWh"),c("HI_mmBtu","HI_mmBtu_per_MWh"))) num(f[[nm[1]]],f$Gen_MWh_adj*f[[nm[2]]],nm[1])
  vals=c("Gen_MWh_adj","CO2_tons","NOx_lbs","SO2_lbs","HI_mmBtu")
  s=f[,lapply(.SD,sum),by=.(Date,Hour),.SDcols=vals][order(Date,Hour)]
  hvals=c("Old_Fossil_Fuels_adj_MWh",vals[-1])
  for(j in 1:5) num(s[[vals[j]]],h[[hvals[j]]],hvals[j])
  num(h$Calibrated_Long_Term_Imports_HQ_MWh,.95*h$Long_Term_Imports_HQ_MW,"HQ")
  num(h$Calibrated_Total_import_net_MWh,with(h,Calibrated_Long_Term_Imports_HQ_MWh+Calibrated_Spot_Market_Imports_HQ_MWh+Calibrated_Import_NYISO_MWh+Calibrated_Import_NBSO_MWh),"import addition")
  stopifnot(all(h$Calibrated_Spot_Market_Imports_HQ_MWh<=.95*h$Spot_Market_Imports_HQ_MW+tol),
    all(h$Calibrated_Import_NYISO_MWh<=.95*h$Imports_NYISO_MW+tol),all(h$Calibrated_Import_NBSO_MWh<=.95*h$Imports_NBSO_MW+tol))
  bal=with(h,Clean_MWh+Calibrated_Total_import_net_MWh+Old_Fossil_Fuels_adj_MWh+New_Fossil_Fuel_MWh+
    Calibrated_Battery_discharge_grid+Calibrated_Shortage_MWh-Demand-Calibrated_Battery_charge_grid-Final_Supply_Surplus_MWh)
  stopifnot(max(abs(bal))<=.005001,all(h$New_Fossil_Fuel_MWh<=.85*h$New_NG_MW+tol))
  stopifnot(all(h$Calibrated_Shortage_MWh>=0),all(h$Biomass_MWh>=0 & h$Biomass_MWh<=h$Biomass_available_MWh+tol))
  if(p=="B1") stopifnot(sum(h$New_Fossil_Fuel_MWh)==0)
  w=new.env(parent=globalenv())
  w$cfg=cfg
  w$eta=sqrt(.85)
  for(obj in parse("../5 Dispatch Curve/dispatch_curve_base_v2.R")) {
    if(is.call(obj) && identical(obj[[1]],as.name("<-")) && as.character(obj[[2]])[1]%in%c("check_priority","check_physics"))eval(obj,w)
  }
  w$check_priority(d,h,.85)
  w$check_physics(h)
  stopifnot(sum(h$CO2_tons)>=0,all(h$New_Fossil_Fuel_MWh>=0))
  num(h$Required_existing_MWh+h$Flexible_existing_MWh,h$Old_Fossil_Fuels_adj_MWh,"final existing")
  num(h$Biomass_MWh,with(h,pmin(Biomass_available_MWh,pmax(0,Demand-Nonbiomass_Clean_MWh-Long_Term_Imports_HQ_MWh-Required_existing_MWh))),"biomass priority")
  num(h$Initial_New_Gas_MWh,d$New_Fossil_Fuel_MWh,"initial gas")
  if(p=="D") stopifnot(sum(h$New_Fossil_Fuel_MWh)>0,any(abs(h$New_Fossil_Fuel_MWh-h$Initial_New_Gas_MWh)>tol))
  for(pass in c("initial","final")){
    b=if(pass=="initial")d else h
    key=if(pass=="initial")"" else "Calibrated_"
    c_in=b[[paste0(key,"Battery_charge_grid")]]
    d_out=b[[paste0(key,"Battery_discharge_grid")]]
    soc=b[[paste0(key,"Storage_status")]]
    prev=shift(soc,fill=0)
    eta=sqrt(.85)
    p_lim=b$battery_power_limit
    storage=b$Storage_MW*8
    num(soc,pmin(storage,prev)+c_in*eta-d_out/eta,"battery balance")
    stopifnot(all(c_in>=-tol & c_in<=p_lim+tol),all(d_out>=-tol & d_out<=p_lim+tol),all(c_in*d_out==0))
    net=with(b,Demand-Clean_MWh-Long_Term_Imports_HQ_MWh)
    n=net-if(pass=="initial")0 else b$Old_Fossil_Fuels_adj_MWh
    num(c_in,pmin(pmax(0,-net),p_lim,pmax(0,storage-prev)/eta),"no fossil or spot charging")
    num(d_out,pmin(pmax(0,n),p_lim,prev*eta),"battery priority")
    num(b$New_Fossil_Fuel_MWh,pmin(.85*b$New_NG_MW,pmax(0,n-d_out)),"gas priority")
  }
  spot=h$Calibrated_Total_import_net_MWh-h$Calibrated_Long_Term_Imports_HQ_MWh
  num(spot,pmin(h$Total_import_max_MWh-h$Long_Term_Imports_HQ_MWh,pmax(0,n-d_out-h$New_Fossil_Fuel_MWh)),"spot priority")
  stopifnot(!any(spot>tol & h$Calibrated_Battery_charge_grid>tol))
  cat(sprintf("PASS synthetic %-2s   %d hours  %d records  %d missing  %d ramp-supported  peak %.8f MWh  gas %.5f TWh  battery %.5f TWh  adjusted fleet %.5f TWh\n",
    p,nrow(h),nrow(f),sum(is.na(f$Gen_MWh_used)),sum(f$Ramp_supported_missing_hour),max(abs(bal)),sum(h$New_Fossil_Fuel_MWh)/1e6,
    sum(h$Calibrated_Battery_discharge_grid)/1e6,sum(f$Gen_MWh_adj)/1e6))
}

for (p in c("D","B1")) {
  d <- model$dispatch_curve(sim,p)
  z <- model$dispatch_curve_adjustments(d)
  h <- model$dispatch_curve_calibrations(d,z$facility,z$plan)
  checks(p,d,z$facility,h)
}

# 6. We vary the synthetic capacities across pathways and keep 96 hours around January 1.
paths <- c("A","B1","B2","B3","C1","C2","C3","D")
window <- hours%/%2L + seq.int(-47L,48L)
days <- calendar$Date[window]
keys <- calendar$DayLabel[window]
small <- mget(c("Fossil_Fuels_NPC","SMR_Facility_Data","CleanBaseload_Facility_Data",
                "New_Fossil_Fuels_NPC","Operating_emission_models"),envir=inputs)
small$Hourly_Installed_Capacity <- rbindlist(lapply(seq_along(paths),function(j) {
  template <- if (paths[j] %in% c("A","D")) "D" else "B1"
  x <- inputs$Hourly_Installed_Capacity[Pathway==template & Date %in% days]
  x[, `:=`(Pathway=paths[j], Solar_MW=Solar_MW*(0.5+j/16), Storage_MW=Storage_MW*j/8)]
  x
}))
small$Demand_data <- inputs$Demand_data[Date %in% days]
small$Fossil_Fuels_hr_maxmin <- inputs$Fossil_Fuels_hr_maxmin[Date %in% days]
small$Fossil_Fuels_Gen <- inputs$Fossil_Fuels_Gen[DayLabel %in% keys]
small$Imports_CF <- inputs$Imports_CF[DayLabel %in% keys]
small$Joint_CF <- inputs$Joint_CF[MonthDay %in% format(days,"%m-%d")]
stream_slice <- draws[seq.int((window[1]-1L)*124L+1L,tail(window,1L)*124L)]
new_model <- function() {
  fresh <- list2env(copy(small),parent=inputs)
  bind_dispatch(fresh,sim,copy(stream_slice))
}
run_path <- function(m,p) {
  initial <- m$dispatch_curve(sim,p)
  units <- m$dispatch_curve_adjustments(initial)
  final <- m$dispatch_curve_calibrations(initial,units$facility,units$plan)
  stopifnot(nrow(final)==length(window),all(final$Pathway==p),all(final$Simulation==sim))
  list(initial=initial,facility=units$facility,plan=units$plan,hourly=final)
}
# 7. We compare every output column while ignoring internal data.table indices.
same_columns <- function(a,b) {
  identical(names(a),names(b)) && all(vapply(names(a),function(k) identical(a[[k]],b[[k]]),logical(1)))
}
set.seed(1000L+sim)
rng_state <- .Random.seed
shared <- new_model()
for (p in paths) {
  expected <- run_path(new_model(),p)
  observed <- run_path(shared,p)
  for (k in names(expected)) {
    if (!same_columns(expected[[k]],observed[[k]])) stop("Shared input mismatch for ",p," in ",k)
  }
  stopifnot(identical(.Random.seed,rng_state),identical(shared$Random_sequence[[sim]],stream_slice))
}
# 8. We ensure that the dispatch leaves all shared table values intact.
for (k in names(small)) {
  if (is.data.table(small[[k]])) stopifnot(same_columns(small[[k]],parent.env(shared)[[k]]))
}
cat("PASS shared inputs across eight pathways match isolated hourly and facility results with unchanged draws.\n")
