# 1. We test both dispatch passes against hourly cases with known energy balances.
options(phased.functions_only=TRUE)
source("../5 Dispatch Curve/dispatch_curve_base_v2.R")
source("build_helper.R")
compile_helper()
setDTthreads(2L)
equal <- function(x,y) stopifnot(length(x)==length(y),max(abs(x-y))<1e-7)
case <- function(load,unit_min=0,limit=100,ramp=100,battery=0,gas=0,
                 spot=0,bio=0,observed=seq_along(load),contract=19) {
  n <- length(load)
  d <- data.table(Demand=100+pmax(0,load)+contract,Nonbiomass_Clean_MWh=100+pmax(0,-load),
    Long_Term_Imports_HQ_MWh=contract,Biomass_available_MWh=bio,
    Storage_MW=battery,battery_power_limit=battery,New_NG_MW=gas,
    Spot_Market_Imports_HQ_MWh=spot/6,Import_NYISO_MWh=spot/3,Import_NBSO_MWh=spot/2,
    Old_Fossil_Fuels_hr_max_MWh=100)
  pre <- priority_schedule(d,.85)$plan
  d[, Old_Fossil_Fuels_net_MWh := pre$request]
  a <- data.table(Facility_Unit.ID="existing",min_gen_MW=unit_min,max_gen_MW=limit,Ramp_MWh=ramp)
  x <- data.table(hour_row=observed,Facility_Unit.ID="existing",Gen_MWh=limit)
  z <- priority_schedule(d,.85,x,a)
  p <- z$plan
  stopifnot(all(p$soc>=0 & p$soc<=8*battery+1e-7),all(p$soc>=pre$soc-1e-7),
            all(abs(diff(z$generation))<=ramp+1e-7),
            all(p$flex>=0),all(p$charge*p$discharge==0),
            all(p$charge<=pmax(0,-load)+1e-7))
  equal(p$floor+p$flex,p$old)
  equal(z$generation,p$old)
  list(pre=pre, final=p, used=z$used)
}

# 2. We serve 10 MWh with 6 MWh from storage, 3 MWh of required generation and 1 MWh of gas.
x <- case(c(-6,-6,10),unit_min=3,battery=6,gas=10,spot=12)
equal(x$pre$gas[3],4)
equal(x$final$gas[3],1)
equal(x$final$discharge[3],6)
equal(x$final$spot[3],0)

# 3. We check that stored energy can displace flexible fossil generation.
x <- case(c(-10,6,10),unit_min=3,battery=10)
equal(x$pre$discharge,c(0,6,2.5))
equal(x$final$discharge,c(0,3,5.5))
equal(x$used,c(0,0,7.5))
equal(x$final$old,c(3,3,4.5))
equal(x$final$flex,c(0,0,1.5))

# 4. We check both ramp directions across gaps in the hourly data.
x <- case(c(0,0,12,0,0),limit=20,ramp=4,observed=c(1L,3L,5L))
equal(x$final$old,c(4,8,12,8,4))
x <- case(c(0,0,4,0,0),limit=20,ramp=4,observed=c(1L,3L,5L))
equal(x$final$old,c(0,0,4,0,0))

# 5. We check the same storage and spot import rules with and without new gas.
x <- case(c(-4,10,20),battery=4,gas=10,spot=6)
equal(x$pre$charge,c(4,0,0))
equal(x$final$gas,c(0,6.6,8.5))
equal(x$final$spot,c(0,0,6))
equal(x$final$old,c(0,0,5.5))
x <- case(c(2,3,6),battery=10,spot=15,bio=5)
equal(x$final$bio,c(2,3,5))
equal(x$final$spot,c(0,0,1))
equal(x$final$charge,c(0,0,0))
cat("PASS required output, storage reuse, both ramp directions, gas priority, no spot charging and no-gas pathways.\n")
