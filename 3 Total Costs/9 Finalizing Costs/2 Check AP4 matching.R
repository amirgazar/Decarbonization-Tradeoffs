# 1. We run this optional sensitivity check after Step 1.
# 2. We compare the assigned AP4 damage rates with county rates for NOx, SO2, PM2.5 and VOC.
# 3. We include new gas plants that use rates from existing units.
suppressPackageStartupMessages(library(data.table))
ap4_check <- function(run, root, save_to=file.path(run,"AP4_matching_sensitivity.csv")) {
  central_components <- file.path(run,"discount_0.02","Components")
  m <- fread(file.path(central_components,"AP4_source_mapping.csv"),colClasses=c(FIPS="character"))
  stopifnot(!anyDuplicated(m$Facility_Unit.ID),all(m$Valuation_mode=="AP4_hybrid"))
  m <- m[Mapping %in% c("EGU_verified_EIS","EGU_same_site_proxy","EGU_county_peer_median")]
  cty <- fread(file.path(root,"3 Total Costs/5 Air Pollutant Emissions Costs/AP4 factors/non_egu_point_USD2020_per_metric_tonne.csv"),
    colClasses=c(fips="character"))
  price <- fread(file.path(central_components,"AP4_valuation_settings.csv"))$AP4_CPI_factor
  stopifnot(nrow(m)>0, !anyDuplicated(cty$fips),all(m$FIPS %in% cty$fips),length(price)==1L)
  pol <- c("NOx","SO2","PM2.5","VOC")
  # 4. We multiply each damage cost by (1 - county rate / assigned rate) to measure the change from county pricing.
  for (p in pol) {
    assigned <- m[[p]]
    stopifnot(all(is.finite(assigned) & assigned>0))
    m[,(p):=1-cty[[p]][match(FIPS,cty$fips)]*price/assigned]
  }
  contributions <- function(kind) {
    cols <- paste0("total_",pol,"_USD")
    path <- file.path(central_components,paste0("Facility_Level_Results_",kind,".csv"))
    x <- fread(path,select=c("Facility_Unit.ID","Simulation","Pathway","Year",cols))
    x <- x[Facility_Unit.ID %in% m$Facility_Unit.ID]
    idx <- match(x$Facility_Unit.ID,m$Facility_Unit.ID)
    x[, `:=`(USD=0.0,method=m$Mapping[idx])]
    for (j in seq_along(cols)) x[,USD:=USD+get(cols[j])*m[[pol[j]]][idx]]
    stopifnot(all(is.finite(x$USD)))
    x[,.(USD=sum(USD)),by=.(method,Pathway,Year)]
  }
  annual <- rbindlist(lapply(c("Existing","New"),contributions))
  result <- rbindlist(lapply(c(.015,.02,.025),function(rate) {
    path <- file.path(run,paste0("discount_",rate))
    # 5. We check that all discount rates use the same AP4 assignments before we discount annual costs.
    maps <- file.path(c(central_components,file.path(path,"Components")),"AP4_source_mapping.csv")
    stopifnot(uniqueN(unname(tools::md5sum(maps)))==1L)
    totals <- fread(file.path(path,"Totals/All_Costs_per_Simulation.csv"))
    n <- uniqueN(totals$Simulation)
    stopifnot(!anyDuplicated(totals,by=c("Simulation","Pathway")),all(totals[,.N,by=Pathway]$N==n))
    x <- totals[,.(Updated_total_bUSD=mean(Total_Costs_mean_bUSD),
                   Updated_air_mUSD=mean(Air_emissions_mean_bUSD)*1e3),by=Pathway]
    v <- annual[,.(delta=sum(USD/(1+rate)^(Year-2024))/n/1e6),by=.(Pathway,method)]
    get_delta <- function(tag) {
      p <- v[method==tag]
      fcoalesce(p$delta[match(sub("[(].*$","",x$Pathway),p$Pathway)],0.0)
    }
    x[,`:=`(Discount_rate=paste0(rate*100,"%"),N=n,
       Verified_EIS_change_mUSD=get_delta("EGU_verified_EIS"),
       Shared_site_change_mUSD=get_delta("EGU_same_site_proxy"),
       County_EGU_change_mUSD=get_delta("EGU_county_peer_median"))]
    x[,Six_proxies_change_mUSD:=Shared_site_change_mUSD+County_EGU_change_mUSD]
    x[,All_changes_mUSD:=Six_proxies_change_mUSD+Verified_EIS_change_mUSD]
    x[,`:=`(Prior_total_bUSD=Updated_total_bUSD-All_changes_mUSD/1000,
         Prior_air_mUSD=Updated_air_mUSD-All_changes_mUSD,
         County_if_no_plant_proxies_bUSD=Updated_total_bUSD-Six_proxies_change_mUSD/1000)]
    x[,Total_change_percent:=All_changes_mUSD/Prior_total_bUSD/10]
    x
  }))
  setcolorder(result,c("Discount_rate","Pathway","Prior_total_bUSD","Updated_total_bUSD","Prior_air_mUSD","Updated_air_mUSD",
       "Verified_EIS_change_mUSD","Shared_site_change_mUSD","County_EGU_change_mUSD","Six_proxies_change_mUSD",
       "All_changes_mUSD","County_if_no_plant_proxies_bUSD","Total_change_percent","N"))
  setorder(result,Discount_rate,Pathway)
  if(!is.null(save_to))fwrite(result,save_to)
  invisible(result)
}
if(sys.nframe()==0L) {
  file_arg <- grep("^--file=",commandArgs(FALSE),value=TRUE)
  script <- normalizePath(gsub("~+~"," ",sub("^--file=","",file_arg),fixed=TRUE))
  root <- dirname(dirname(dirname(script)))
  home <- file.path(dirname(root),"Results","Cost runs")
  args <- commandArgs(trailingOnly=TRUE)
  run <- if(length(args))args[1] else readLines(file.path(home,"Last_output.txt"),n=1L)
  setDTthreads(3L)
  ap4_check(run,root)
}
