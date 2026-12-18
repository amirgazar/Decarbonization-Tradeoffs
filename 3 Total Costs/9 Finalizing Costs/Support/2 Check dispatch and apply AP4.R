# 1. We check annual dispatch totals and match each generating unit to AP4 damage rates.
check_dispatch <- function(final, expected) {
 suppressPackageStartupMessages(library(data.table))
 required <- c("Yearly_Results.csv","Yearly_Facility_Level_Results.csv","Yearly_Results_Shortages.csv","Coverage_and_accounting.csv","SUMMARY_COMPLETE.txt")
 absent <- required[!file.exists(file.path(final,required))]
 if(length(absent)) stop("Dispatch download incomplete: ",paste(absent,collapse=", "))
 paths <- c("A","B1","B2","B3","C1","C2","C3","D")
 y <- fread(file.path(final,required[1])); f <- fread(file.path(final,required[2]),
  select=c("Simulation","Pathway","Year","Facility_Unit.ID","total_generation_GWh","total_CO2_tons",
           "total_NOx_lbs","total_SO2_lbs","total_HI_mmBtu","State","Fuel_type_1"))
 s <- fread(file.path(final,required[3])); c <- fread(file.path(final,required[4]))
 check_grid <- function(x,keys,grid,label) {
  if(!all(keys %in% names(x))) stop(label,": missing keys")
  if(anyNA(x[,..keys]) || anyDuplicated(x,by=keys) ||
     nrow(x)!=nrow(grid) || nrow(fsetdiff(x[,..keys],grid)) ||
     nrow(fsetdiff(grid,x[,..keys]))) stop(label,": incomplete or duplicate simulation/pathway/year keys")
 }
 grid <- CJ(Simulation=as.integer(expected),Pathway=paths,Year=2025:2050)
 check_grid(y,c("Simulation","Pathway","Year"),grid,"Yearly results")
 check_grid(c,c("Simulation","Pathway"),CJ(Simulation=as.integer(expected),Pathway=paths),"Coverage")
 if(!nrow(s) || !all(c("Simulation","Pathway") %in% names(s)) ||
    any(!s$Simulation %in% expected) || any(!s$Pathway %in% paths)) stop("Invalid shortages scope")
 if(!all(c("Hours","Peak_balance_error") %in% names(c)) || anyNA(c) ||
    any(c$Hours!=227904) || any(!is.finite(c$Peak_balance_error)) ||
    any(c$Peak_balance_error<0 | c$Peak_balance_error>0.005001)) stop("Coverage/accounting check failed")
 key <- c("Simulation","Pathway","Year","Facility_Unit.ID")
 if(!all(key %in% names(f)) || anyNA(f[,..key]) || anyDuplicated(f,by=key)) stop("Invalid facility keys")
 fg <- unique(f[,.(Simulation,Pathway,Year)])
 check_grid(fg,c("Simulation","Pathway","Year"),grid,"Facility annual coverage")
 numeric_ok <- function(x) all(vapply(x,function(v)!is.numeric(v)||all(is.finite(v)),logical(1)))
 if(!numeric_ok(y)||!numeric_ok(f)||!numeric_ok(s)) stop("Nonfinite annual inputs")
 mass <- c("total_generation_GWh","total_CO2_tons","total_NOx_lbs","total_SO2_lbs","total_HI_mmBtu")
 regional <- c("Old_Fossil_Fuels_adj_MWh","CO2_tons","NOx_lbs","SO2_lbs","HI_mmBtu")
 if(!all(mass %in% names(f)) || !all(regional %in% names(y))) stop("Missing activity/emission columns")
 if(any(vapply(mass,function(k)min(f[[k]])<0,logical(1))))stop("Negative activity/emissions")
 a <- f[,lapply(.SD,sum),by=.(Simulation,Pathway,Year),.SDcols=mass]
 a[,total_generation_GWh:=total_generation_GWh*1000]
 setnames(a,mass,paste0("facility_",regional))
 q <- merge(y,a,by=c("Simulation","Pathway","Year"),all=TRUE)
 for(k in setdiff(regional,"HI_mmBtu")) if(max(abs(q[[k]]-q[[paste0("facility_",k)]]))>1e-4)stop("Annual reconciliation failed: ",k)
 # 2. We record any difference between capped facility heat input and uncapped regional heat input.
 # 3. We use facility heat input to estimate particulate emissions.
 provenance <- paste(readLines(file.path(final,"SUMMARY_COMPLETE.txt"),warn=FALSE),collapse=" ")
 heat_delta <- q$HI_mmBtu-q$facility_HI_mmBtu
 backup_cap <- grepl("Backup aggregation",provenance,fixed=TRUE) && grepl("Active backup formulas retained",provenance,fixed=TRUE)
 if(any(abs(heat_delta)>1e-4) && (!backup_cap || any(heat_delta < -1e-4)))stop("Unexplained facility/regional heat-input discrepancy")
 heat_check <- q[,.(Simulation,Pathway,Year,Regional_uncapped_HI_mmBtu=HI_mmBtu,Facility_capped_HI_mmBtu=facility_HI_mmBtu)]
 heat_check[,Reduction_mmBtu:=Regional_uncapped_HI_mmBtu-Facility_capped_HI_mmBtu]
 if(any(abs(heat_delta)>1e-4))cat("Recorded backup heat cap: maximum reduction",max(heat_delta),"MMBtu; maximum fraction",max(heat_delta/pmax(1,q$HI_mmBtu)),". Hourly cap reconstruction remains unverified.\n")
 balance_cols <- c("Clean_MWh","Old_Fossil_Fuels_adj_MWh","New_Fossil_Fuel_MWh","Calibrated_Total_import_net_MWh","Calibrated_Battery_discharge_grid","Calibrated_Shortage_MWh","Demand","Calibrated_Battery_charge_grid","Calibrated_Curtailments_MWh","Hours_present")
 if(!all(balance_cols %in% names(y)))stop("Missing annual energy balance columns")
 residual <- with(y,Clean_MWh+Old_Fossil_Fuels_adj_MWh+New_Fossil_Fuel_MWh+Calibrated_Total_import_net_MWh+Calibrated_Battery_discharge_grid+Calibrated_Shortage_MWh-Demand-Calibrated_Battery_charge_grid-Calibrated_Curtailments_MWh)
 if(any(y$Hours_present!=ifelse(y$Year%%4==0,8784,8760)) || any(abs(residual)>y$Hours_present*.005001))stop("Annual hours/balance check failed")
 cat("Dispatch checks passed:",length(expected),"simulations;",nrow(y),"annual pathway rows.\n")
 cat("Annual checks do not certify hourly constraints. Summary provenance:\n",paste(readLines(file.path(final,"SUMMARY_COMPLETE.txt"),warn=FALSE),collapse="\n"),"\n")
 invisible(list(yearly=y,facility=f,coverage=c,heat_check=heat_check))
}

apply_ap4 <- function(activity, root, output, cpi, mode="AP4_hybrid") {
 if(!mode %in% c("AP4_hybrid","AP4_common4","AP3_pipeline"))stop("Unknown air valuation mode")
 native <- file.path(root,"3 Total Costs/5 Air Pollutant Emissions Costs/AP4 factors")
 pol <- c("NOx","SO2","PM2.5","VOC")
 e <- fread(file.path(native,"egu_point_USD2020_per_metric_tonne.csv"),colClasses=c(orispl="character",fips="character"))
 c <- fread(file.path(native,"non_egu_point_USD2020_per_metric_tonne.csv"),colClasses=c(fips="character"))
 price <- cpi$value[as.Date(cpi$date)==as.Date("2024-01-01")]/cpi$value[as.Date(cpi$date)==as.Date("2020-07-01")]
 if(length(price)!=1 || !is.finite(price) || price<=0)stop("Missing AP4 CPI anchor")
 # 4. We keep each unit's emissions and location when we assign damage rates.
 meta <- fread(file.path(root,"2 Generation Expansion Model/2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/1 Fossil Fuels Facilities Data/Fossil_Fuel_Facilities_Data.csv"),
   select=c("Facility_Unit.ID","Facility_ID","Facility_Name","Latitude","Longitude","Unit_Type","Primary_Fuel_Type","Secondary_Fuel_Type"))
 if(anyDuplicated(meta$Facility_Unit.ID))stop("Duplicate source metadata")
 map <- unique(activity[,.(Facility_Unit.ID,FIPS=sprintf("%05d",as.integer(GEOID)))])
 targets <- meta[match(map$Facility_Unit.ID,meta$Facility_Unit.ID)]
 map[,Facility_ID:=as.character(targets$Facility_ID)]
 if(anyDuplicated(map$Facility_Unit.ID)||anyNA(map)||!all(grepl("^[0-9]{5}$",map$FIPS)))stop("Ambiguous facility geography")
 count <- e[!is.na(orispl)&nzchar(orispl),.N,by=orispl]
 # 5. We count only direct ORISPL matches in AP4_matches. We record EIS matches and proxies separately.
 map[,AP4_matches:=count$N[match(Facility_ID,count$orispl)]]
 map[is.na(AP4_matches),AP4_matches:=0L]
 if(any(map$AP4_matches>1))stop("Ambiguous AP4 ORISPL match")
 if(anyDuplicated(c$fips)||!all(map$FIPS %in% c$fips))stop("Missing/duplicate AP4 county proxy")

 # 6. We match plants without an ORISPL code by EIS identifier and check both names, the county and the distance between coordinates.
 links <- data.table(id=c("2367","589","51026","58054"),eis_id=c("7287811","7773211","7774911","17167211"),
                     token=c("Schiller","McNeil","Ryegate","Burgess"))
 # 7. We treat a different plant at the same site as a proxy. We allow reversed fuel order at West Medway.
 sites <- c("54324"="51030","59882"="1592")
 camp <- fread(file.path(root,"4 External Data/U.S. EPA CAMPD/States Historical and Simulated Data/USA/Facilities_Data_USA.csv"),
   select=c("Facility_ID","Unit_Type","Primary_Fuel_Type","Secondary_Fuel_Type"),colClasses=c(Facility_ID="character"))
 clean <- function(x)tolower(trimws(x))
 camp <- unique(camp[Facility_ID %in% count[N==1L,orispl],.(id=Facility_ID,tech=clean(Unit_Type),
   fuel=clean(Primary_Fuel_Type),second=clean(Secondary_Fuel_Type))])
 distance <- function(u,d) {
   rad <- pi/180
   h <- sin((u$Latitude-d$lat)*rad/2)^2+cos(u$Latitude*rad)*cos(d$lat*rad)*sin((u$Longitude-d$lon)*rad/2)^2
   12742*asin(sqrt(pmin(h,1)))
 }
 assignments <- lapply(seq_len(nrow(map)),function(i) {
   id <- map$Facility_ID[i]
   target_fips <- map$FIPS[i]
   unit <- targets[i]
   if(map$AP4_matches[i]==1L) {
     src <- e[orispl==id]
     how <- "EGU_exact_plant"
   } else if(id %in% links$id) {
     link_row <- match(id,links$id)
     key <- links[link_row]
     src <- e[as.character(eis)==key$eis_id]
     if(nrow(src)!=1L || (!is.na(src$orispl)&&nzchar(src$orispl)) ||
        !grepl(key$token,unit$Facility_Name,ignore.case=TRUE) || !grepl(key$token,src$name,ignore.case=TRUE) ||
        distance(unit,src)>.2)stop("Check AP4 EIS crosswalk for ",id)
     how <- "EGU_verified_EIS"
   } else {
     technology <- clean(unit$Unit_Type)
     primary <- clean(unit$Primary_Fuel_Type)
     secondary <- clean(unit$Secondary_Fuel_Type)
     if(id %in% names(sites)) {
       donor <- sites[[id]]
       src <- e[orispl==donor]
       compatible <- camp[id==donor & tech==technology &
         (fuel==primary | (fuel==secondary & second==primary & nzchar(secondary)))]
       if(nrow(src)!=1L || !nrow(compatible) || distance(unit,src)>.5)stop("Check shared AP4 site for ",id)
       how <- "EGU_same_site_proxy"
     } else {
       # 8. We count each eligible plant once, even if several units qualify.
       candidates <- camp[tech==technology & fuel==primary,id]
       src <- e[fips==target_fips & orispl %in% candidates]
       how <- if(nrow(src))"EGU_county_peer_median" else "county_nonEGU_proxy"
     }
   }
   if(any(src$fips!=target_fips))stop("AP4 facility outside source county for ",id)
   ref <- if(nrow(src))src else c[fips==target_fips]
   rates <- lapply(pol,function(p) {
     x <- ref[[p]]
     if(!length(x)||any(!is.finite(x)|x<0))stop("Invalid AP4 rate for ",id," ",p)
     median(x)*price
   })
   join_ids <- function(x)paste(x[!is.na(x) & nzchar(x)],collapse="|")
   detail <- data.table(Mapping=how,Native_FIPS=if(nrow(src))target_fips else NA_character_,County_mismatch=FALSE,
     Source_ORISPL=join_ids(src$orispl),Source_EIS=join_ids(as.character(src$eis)),Source_name=join_ids(src$name),
     Source_distance_km=join_ids(sprintf("%.3f",distance(unit,src))),EGU_sources=nrow(src))
   cbind(detail,as.data.table(setNames(rates,pol)))
 })
 map <- cbind(map,rbindlist(assignments))
 setcolorder(map,c("Facility_Unit.ID","FIPS","Facility_ID","AP4_matches","Mapping","Native_FIPS","County_mismatch",pol))
 map[,`:=`(Rate_units="2024 USD per metric tonne",Valuation_mode=mode)]
 fwrite(map,file.path(output,"AP4_source_mapping.csv"),na="")
 old <- unique(activity[,c("Facility_Unit.ID",pol,"PM10","CO"),with=FALSE])
 if(anyDuplicated(old$Facility_Unit.ID))stop("AP3 rates vary within a unit")
 fwrite(old,file.path(output,"AP3_reference_coefficients.csv"))
 if(mode!="AP3_pipeline") {
  idx <- match(activity$Facility_Unit.ID,map$Facility_Unit.ID)
  for(p in pol)set(activity,j=p,value=map[[p]][idx])
  if(mode=="AP4_common4")activity[,`:=`(PM10=0,CO=0)]
 }
 # 9. We use the CPI to convert the AP4 value of a statistical life to January 2024 dollars.
 attr(activity,"AP4_VSL") <- 9972805.091358194*price
 fwrite(data.table(Mode=mode,AP4_CPI_factor=price,AP4_VSL_USD2024=9972805.091358194*price,
  PM_coarse_CO=if(mode=="AP4_common4")"Excluded in common-four sensitivity" else "AP3 PM10 coefficient applied to coarse PM (PM10–2.5) only, with CO valued separately",
  NH3="AP4 coefficient available; NH3 mass is not modeled"),file.path(output,"AP4_valuation_settings.csv"))
 activity
}

