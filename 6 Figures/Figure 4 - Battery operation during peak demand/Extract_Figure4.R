# 1. We read the hourly results for simulation 1 from an RDS or CSV file.
suppressPackageStartupMessages(library(data.table))
setDTthreads(2L)
args <- commandArgs(TRUE)
if (length(args)!=3L) stop("Supply B1_simulation_1_hourly.csv, the full Final directory and the Figure 4 directory.")
stopifnot(any(grepl("dispatch_0001_1000_05",readLines(file.path(args[2],"run.json")))))
keep <- c("Simulation","Pathway","Year","Date","Hour","WeatherYear","Demand",
  "Old_Fossil_Fuels_adj_MWh","New_Fossil_Fuel_MWh","Nuclear_MWh","Hydro_MWh","SMR_MWh",
  "Biomass_MWh","Calibrated_Long_Term_Imports_HQ_MWh","Calibrated_Spot_Market_Imports_HQ_MWh",
  "Calibrated_Import_NYISO_MWh","Calibrated_Import_NBSO_MWh","Onshore_MWh","Offshore_MWh",
  "Solar_MWh","Calibrated_Battery_charge_grid","Calibrated_Battery_discharge_grid",
  "Calibrated_Storage_status","Storage_MW","Calibrated_Shortage_MWh","Final_Supply_Surplus_MWh",
  "CO2_tons","NOx_lbs","SO2_lbs","HI_mmBtu")
if (grepl("[.]rds$",args[1],ignore.case=TRUE)) {
  h <- as.data.table(readRDS(args[1])$hourly)[,..keep]
} else {
  h <- fread(file=args[1],select=keep)
}
h[, Date:=as.IDate(Date)]
setorder(h,Date,Hour)
stopifnot(nrow(h)==227904L, all(h$Simulation==1L),all(h$Pathway=="B1"),
          all(h$Date==rep(seq(as.IDate("2025-01-01"),as.IDate("2050-12-31"),by=1),each=24)),
          all(h$Hour==rep(1:24,9496)), all(as.integer(format(h$Date,"%Y"))==h$Year),
          !anyNA(h))
# 2. We compare annual totals, peak storage, hours and weather years with the annual dispatch results.
additive <- setdiff(keep,c("Simulation","Pathway","Year","Date","Hour","WeatherYear","Calibrated_Storage_status","Storage_MW"))
a <- fread(file=file.path(args[2],"Yearly_Results.csv"),
           select=c("Simulation","Pathway","Year","Hours_present","Shortage_hours","Peak_SOC_MWh","WeatherYear",additive))[
             Simulation==1L & Pathway=="B1"][order(Year)]
b <- h[,c(lapply(.SD,sum),list(Hours_present=.N,Shortage_hours=sum(Calibrated_Shortage_MWh>0),
     Peak_SOC_MWh=max(Calibrated_Storage_status),WeatherYear=unique(WeatherYear))),.SDcols=additive,by=Year]
stopifnot(identical(a$Year,b$Year),nrow(b)==26L)
checks <- rbindlist(lapply(setdiff(names(b),"Year"),function(v) {
  data.table(Year=a$Year,Field=v,Annual=a[[v]],Hourly_sum_or_statistic=b[[v]],Absolute_error=abs(a[[v]]-b[[v]]))
}))
print(checks[,.(Max_error=max(Absolute_error)),by=Field])
if (any(checks$Absolute_error>1e-4)) stop("Mismatch with the annual B1 checks.")
# 3. We check the battery energy balance and the balance of supply and demand each hour.
eta <- sqrt(0.85)
soc <- with(h, pmin(shift(Calibrated_Storage_status,fill=0),Storage_MW*8)+
        Calibrated_Battery_charge_grid*eta-Calibrated_Battery_discharge_grid/eta)
supply <- rowSums(h[, .SD, .SDcols=keep[8:20]])
residual <- with(h,supply+Calibrated_Battery_discharge_grid+Calibrated_Shortage_MWh-
                 Demand-Calibrated_Battery_charge_grid-Final_Supply_Surplus_MWh)
stopifnot(max(abs(soc-h$Calibrated_Storage_status))<1e-6,max(abs(residual))<=0.005001)
# 4. We select all 336 hours from January 17 through January 30, 2050.
print(h[Year==2050][which.max(Demand),.(Date,Hour,Demand)])
x <- h[Date>="2050-01-17" & Date<"2050-01-31"]
x[, SOC_pct:=100*Calibrated_Storage_status/(8*Storage_MW)]
print(x[,.(Load=max(Demand),Shortage=sum(Calibrated_Shortage_MWh),Surplus=sum(Final_Supply_Surplus_MWh),
           Charge=sum(Calibrated_Battery_charge_grid),Discharge=sum(Calibrated_Battery_discharge_grid),
           Wind_min=min(Onshore_MWh+Offshore_MWh),SOC_min=min(SOC_pct)),by=Date])
stopifnot(nrow(x)==336L,all(is.finite(x$SOC_pct)))
fwrite(x,file.path(args[3],"Figure4.csv"))
fwrite(checks,file.path(args[3],"Figure4_annual_checks.csv"))
