# 1. We run this check via python3 -B check_weather.py from the validation directory.
options(phased.functions_only=TRUE)
source("../5 Dispatch Curve/dispatch_curve_base_v2.R")
setDTthreads(2L)
tmp <- commandArgs(TRUE)[1L]
expected <- fread(file=file.path(tmp,"expected.csv"))
joint <- validate_joint(fread(file="../2 Generation/1 Clean Generation/1 Wind and Solar/1 Wind and Solar CF/ISONE_joint_renewable_CF_2000-2023_EPT.csv"))
dates <- rep(seq(as.Date("2025-01-01"),as.Date("2050-12-31"),by="day"),each=24)
hours <- rep(1:24,length.out=length(dates))
calendar_year <- year(dates)
stopifnot(pick_weather_year(2025L,c(99L,91L,90L))==2023L,
          pick_weather_year(2028L,c(97L,99L,96L))==2020L)
for (id in unique(expected$Simulation)) {
  first <- readBin(file.path(tmp,paste0(id,".bin")),integer(),n=length(hours),size=1L,signed=FALSE)
  w <- sample_weather(dates,hours,first,joint)
  ref <- expected[Simulation==id]
  stopifnot(nrow(w)==227904L,!anyNA(w),all(w$WeatherYear==rep(ref$WeatherYear,ref$Hours)),
            all(w$LocalHour==hours),all(w$MonthDay==format(dates,"%m-%d")),
            all(leap_year(w$WeatherYear)==leap_year(calendar_year)),sum(w$MonthDay=="02-29")==144L)
  # 2. We compare all three hourly trajectories with the original rows in source order.
  by_year <- split(seq_len(nrow(joint)),joint$WeatherYear)
  pos <- unlist(by_year[as.character(ref$WeatherYear)],use.names=FALSE)
  for (col in c("Solar_CF","Onshore_CF","Offshore_CF")) stopifnot(identical(w[[col]],joint[[col]][pos]))
  cat("PASS",id,": 26 annual choices, 227904 aligned hours and all three CFs\n")
}
stopifnot(nrow(expected)==364L)
stopifnot(identical(as.data.frame(expected[Simulation<=10]), as.data.frame(fread(file="../5 Dispatch Curve/Weather_years_1_10.csv"))))
