# 1. We run all 13 cost modules, check the totals and export the tables.
# 2. We call the files in Support automatically. We run Steps 2 and 3 only when needed.

sha256_file <- function(path) {
  f <- file(path, "rb")
  on.exit(close(f))
  paste0(openssl::sha256(f))
}

# 3. We export the plant and county references used by Module 10 for the 2% figure.
figure6_tables <- function(run, root=Sys.getenv("PHASED_ROOT", unset=getwd())) {
  d <- file.path(run,"discount_0.02","Components")
  fleet <- fread(file.path(root,"2 Generation Expansion Model","2 Generation","2 Fossil Generation",
    "1 Existing Fossil Fuels","1 Fossil Fuels Facilities Data","Fossil_Fuel_Facilities_Data.csv"),
    select=c("Facility_Unit.ID","Retirement_year","min_gen_MW"))
  u <- fread(file.path(d,"Facility_Level_airpollutant_costs.csv"))
  u <- fleet[u,on="Facility_Unit.ID"]
  county <- u[,.(Facility_Unit.ID,Facility_ID,State,County,GEOID=as.integer(GEOID),
    County_source=fifelse(is.na(min_gen_MW),"Facility data","Unit county lookup"))]
  # 4. We recover the fixed damage per MMBtu from the first block of plant records.
  keys <- c("Simulation","Pathway","Year","Facility_Unit.ID")
  n <- nrow(u)*26L*8L
  a <- fread(file.path(run,"Yearly_Facility_Level_Results_County_added_in.csv"),
    nrows=n, select=c(keys,"total_HI_mmBtu"))
  other <- c("total_PM2.5_USD","total_PM_coarse_USD","total_CO_USD","total_VOC_USD")
  b <- fread(file.path(d,"Facility_Level_Results_Existing.csv"),nrows=n,select=c(keys,other))
  m <- merge(a,b,by=keys)
  m[, dollars:=rowSums(.SD),.SDcols=other]
  h <- m[total_HI_mmBtu>0,.(heat=sum(dollars)/sum(total_HI_mmBtu)),by=Facility_Unit.ID]
  u[h,on="Facility_Unit.ID",heat:=i.heat]
  units <- u[,.(Facility_Unit.ID,Retirement_year,min_gen_MW,FIPS=as.integer(GEOID),
    pm=PM_lbs_mmBTU,NOx,SO2,PM2.5,AP3_PM10=PM10,CO,VOC,heat)]
  # 5. We retain the assigned donor IDs and divide realized damages by delivered MWh.
  fields <- c("total_NOx_USD","total_SO2_USD",other)
  g <- fread(file.path(d,"Facility_Level_Results_New.csv"),select=c("Facility_ID","Year",
    "Commissioning_Year","Facility_Unit.ID","mean_NOx_lbs_MW","mean_SO2_lbs_MW","mean_Heat_Input_mmBtu",
    "Estimated_NameplateCapacity_MW","New_Fossil_Fuel_TWh","mean_CO2_tons_MW",fields))
  sites <- unique(g[,.(Facility_ID,Year=Commissioning_Year,donor=Facility_Unit.ID,mean_NOx_lbs_MW,
    mean_SO2_lbs_MW,mean_Heat_Input_mmBtu,Estimated_NameplateCapacity_MW)])
  g[, dollars:=rowSums(.SD),.SDcols=fields]
  gas <- data.table(Year=2025:2050,co2_per_MWh=unique(g$mean_CO2_tons_MW)*0.90718474,Air_per_MWh=0)
  rates <- g[,.(value=sum(dollars)/(1e6*sum(New_Fossil_Fuel_TWh))),by=Year]
  gas[rates,on="Year",Air_per_MWh:=i.value]
  stopifnot(!anyDuplicated(units$Facility_Unit.ID),nrow(units)==nrow(fleet[Retirement_year>=2025]),all(is.finite(units$heat)),uniqueN(g$mean_CO2_tons_MW)==1L,
            !anyDuplicated(sites$Facility_ID),nrow(sites)==18L,all(is.finite(gas$Air_per_MWh)))
  list(Unit_factors=units,Unit_county_lookup=county,New_gas_donors=sites,New_gas_factors=gas)
}

# 6. We split the Québec purchase cost by discounted deliveries because we use the same price for contract and spot imports.
export_cost_csvs <- function(run, final, output) {
  stopifnot(file.exists(file.path(run,"COMPLETE.txt")))
  annual <- fread(file.path(final, "Yearly_Results.csv"), select = c("Simulation","Pathway","Year",
    "Calibrated_Long_Term_Imports_HQ_MWh","Calibrated_Spot_Market_Imports_HQ_MWh",
    "Calibrated_Import_NBSO_MWh","Calibrated_Import_NYISO_MWh"))
  rates <- c(0.015,0.02,0.025)
  detail <- rbindlist(lapply(rates, function(rate) {
    folder <- file.path(run,paste0("discount_",rate))
    costs <- fread(file.path(folder, "Totals/All_Costs_per_Simulation.csv"))
    parts <- cost_components(costs,folder)
    parts[, Simulation:=as.integer(Simulation)]
    deliveries <- annual[, .(lt=sum(Calibrated_Long_Term_Imports_HQ_MWh * (1+rate)^(2024-Year)),
        spot=sum(Calibrated_Spot_Market_Imports_HQ_MWh * (1+rate)^(2024-Year))),
        by=.(Simulation,Pathway)]
    parts[, Dispatch:=sub("[(].*$","",Pathway)]
    parts[deliveries,on=.(Simulation,Dispatch=Pathway),
          QC_contract:=Imports_QC*fifelse(i.lt+i.spot>0,i.lt/(i.lt+i.spot),0)]
    parts[, QC_spot:=Imports_QC-QC_contract]
    parts[costs,on=.(Simulation,Pathway),Total:=i.Total_Costs_mean_bUSD]
    parts[, Minus_B1:=Total-Total[Pathway=="B1"],by=Simulation]
    parts[, .(Discount_rate=paste0(100*rate,"%"),Simulation,Pathway,QC_contract,QC_spot,
      NBSO_spot=Imports_NBSO,NYISO_spot=Imports_NYISO,CAPEX,FOM,VOM,Fuel,Unmet_demand,
      Air_emissions,GHG,CAN_CAPEX,CAN_FOM,CAN_VOM,CAN_CH4,Total,Minus_B1)]
  }))
  stopifnot(!anyNA(detail),nrow(detail)==27L*uniqueN(annual$Simulation),
            max(abs(rowSums(detail[,4:18])-detail$Total))<1e-8)
  figure <- figure_costs(detail)
  # 7. We recover the shared unit price from the cost and volume of all links at 2%.
  delivered <- annual[, .(QC=sum((Calibrated_Long_Term_Imports_HQ_MWh+Calibrated_Spot_Market_Imports_HQ_MWh)*1.02^(2024-Year)),
    NBSO=sum(Calibrated_Import_NBSO_MWh*1.02^(2024-Year)),NYISO=sum(Calibrated_Import_NYISO_MWh*1.02^(2024-Year))),by=Simulation]
  paid <- detail[Discount_rate=="2%" & Pathway!="B3(2)",.(QC=sum(QC_contract+QC_spot),NBSO=sum(NBSO_spot),NYISO=sum(NYISO_spot)),by=Simulation]
  setorder(paid,Simulation);setorder(delivered,Simulation)
  stopifnot(identical(paid$Simulation,delivered$Simulation))
  for (k in c("QC","NBSO","NYISO")) paid[, (k):=get(k)*1e9/delivered[[k]]]
  stopifnot(all(is.finite(as.matrix(paid))))
  cfg <- if(file.exists(file.path(final,"run.json")))jsonlite::read_json(file.path(final,"run.json")) else
    list(run=basename(final),retirement_timing="end_of_year_BC")
  tables <- list(Cost_summary=cost_summary(detail), Detailed_costs=detail, Costs_by_simulation=figure,
      Component_means=figure[,lapply(.SD,mean),by=Pathway,.SDcols=3:11],Import_prices=paid)
  tables <- c(tables,figure6_tables(run))
  if(dir.exists(output))stop("Cost CSVs already exist. Use --output with a new directory.")
  dir.create(output,recursive=TRUE)
  for(k in names(tables))fwrite(tables[[k]],file.path(output,paste0(k,".csv")))
  files <- list.files(output,pattern="[.]csv$")
  meta <- list(cost_run=basename(run),dispatch=cfg$run,retirement_timing=cfg$retirement_timing,simulations=uniqueN(detail$Simulation),
    years=c(2025,2050),units="Billions of January 2024 USD discounted to 2024",
    dispatch_manifest_sha256=if(file.exists(file.path(final,"Final_checksums.txt")))sha256_file(file.path(final,"Final_checksums.txt")) else NULL,
    outputs_sha256=setNames(lapply(file.path(output,files),sha256_file),files))
  book <- "1 Decarbonization Pathways/Decarbonization_Pathways.xlsx"
  meta$inputs_sha256 <- setNames(list(sha256_file(file.path(Sys.getenv("PHASED_ROOT",unset=getwd()),book))),book)
  meta$air_model <- fread(file.path(run,"Run_settings.csv"))$Air_model
  jsonlite::write_json(meta,file.path(output,"Run.json"),auto_unbox=TRUE,pretty=TRUE)
}
figure_costs <- function(detail) {
  x <- detail[Discount_rate == "2%", .(Simulation, Pathway, CAPEX = CAPEX + CAN_CAPEX,
       FOM = FOM + CAN_FOM, VOM = VOM + CAN_VOM, Imports = QC_contract + QC_spot + NBSO_spot + NYISO_spot,
       Fuel, GHG = GHG + CAN_CH4, Unmet_demand, Air_emissions, Total)]
  stopifnot(max(abs(rowSums(x[, 3:10]) - x$Total)) < 1e-9)
  x
}

# 8. We summarize costs and paired differences, then count simulations with lower costs than B1.
cost_summary <- function(x) {
  x[, .(Total = mean(Total), Minus_B1 = mean(Minus_B1),
        Contract = mean(QC_contract), Spot = mean(QC_spot + NBSO_spot + NYISO_spot),
        Direct = mean(Total - GHG - CAN_CH4 - Air_emissions - Unmet_demand),
        Total_P05 = quantile(Total, .05), Total_P50 = median(Total), Total_P95 = quantile(Total, .95),
        Minus_B1_P05 = quantile(Minus_B1, .05), Minus_B1_P50 = median(Minus_B1),
        Minus_B1_P95 = quantile(Minus_B1, .95), Below_B1 = sum(Minus_B1 < 0), Simulations = .N),
    by = .(Discount_rate, Pathway)]
}

# 9. We use the completed dispatch archive. We require an explicit folder if several runs match.
results_folder <- function(root, pilot=FALSE) {
  base <- file.path(dirname(root),"Results")
  paths <- if (pilot) c(Sys.glob(file.path(base,"Archive","Previous","*")), Sys.glob(file.path(base,"*"))) else
    Sys.glob(file.path(base,"*","Full_1000_*"))
  paths <- paths[vapply(paths,function(p) length(Sys.glob(file.path(p,"Final*","run.json")))>0L,logical(1))]
  if (length(paths)!=1L) stop("Specify the results folder for the completed dispatch run.")
  paths
}

if (sys.nframe()==0L) {
  args <- commandArgs(trailingOnly=TRUE)
  fn <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE),value=TRUE))
  home <- dirname(normalizePath(gsub("~+~"," ",fn,fixed=TRUE)))
  root <- dirname(dirname(home))
  option <- function(flag, fallback) {
    i <- match(flag,args)
    if(is.na(i))return(fallback)
    if(i==length(args)||startsWith(args[i+1L],"--"))stop("Missing value for ",flag)
    args[i+1L]
  }
  stopifnot(all(args[startsWith(args,"--")] %in% c("--pilot","--historical","--results","--output","--check-inputs")))
  packages <- file.path(root,".venv/lib/R-cost")
  if(dir.exists(packages)){
    Sys.setenv(R_LIBS_USER=packages)
    .libPaths(c(packages,.libPaths()))
  }
  suppressPackageStartupMessages(library(data.table))
  pilot <- "--pilot" %in% args
  historical <- "--historical" %in% args
  if(pilot && historical)stop("Select one dispatch archive.")
  check_only <- "--check-inputs" %in% args
  Sys.setenv(PHASED_ROOT=root, PHASED_COMPACT_AIR=Sys.getenv("PHASED_COMPACT_AIR",unset="1"))
  options(phased.load_only=check_only,phased.pilot=pilot)
  if (!check_only) {
    results <- option("--results",if (historical) dirname(Sys.getenv("PHASED_FINAL",unset="Final")) else results_folder(root,pilot))
    if (historical) {
      final <- Sys.getenv("PHASED_FINAL",unset=file.path(results,"Final"))
    } else {
      final <- Sys.glob(file.path(results,"Final*"))
      final <- final[file.exists(file.path(final,"Yearly_Results.csv"))]
      if (length(final)!=1L) stop("Expected one completed dispatch folder in ",results)
    }
    # 10. We preserve the dispatch archive's naming convention for its sibling cost folder.
    output <- option("--output",file.path(results,if(historical)"Historical_costs_1000" else sub("^Final","Costs",basename(final))))
    # We keep existing costs and prevent later stages from reading a previous run.
    if (file.exists(output)) stop("Cost output already exists at ", output,
      ". Use a fresh study directory or specify a new --output for a separate export.")
    Sys.setenv(PHASED_FINAL=final)
  } else {
    # 11. We check the input files and R packages without running the cost modules.
    stopifnot(all(file.exists(c(file.path(root,"4 External Data/NREL ATB",c("2024-ATBe.csv","ATB_2021_Fuel_Costs_Fossil.xlsx")),
      file.path(home,"Inputs/Unit_county_lookup.csv"),
      file.path(home,"Inputs/CPIAUCSL_2000_to_2024-01-01.rds")))))
    for(k in c("readxl","purrr","scales","stringr","ggplot2","digest"))loadNamespace(k)
  }
  source(file.path(home,"Support/1 Prepare ATB and run modules.R"))
  if(!check_only) {
    # 12. We write the new summaries to the selected cost directory.
    export_cost_csvs(cost_run,final,output)
    message("Cost CSVs saved in ",output)
  }
}
