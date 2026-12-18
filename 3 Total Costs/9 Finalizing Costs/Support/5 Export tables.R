# 1. We use the same simulation draws for the cost tables and figures.
# 2. We report each jurisdiction separately so the B3 import breakdown stays visible.
cost_components <- function(totals, folder) {
 imports <- fread(file.path(folder,"Components/Imports.csv"))
 imports[,Simulation:=as.character(Simulation)]
 ids <- as.character(sort(unique(totals$Simulation)))
 paths <- c("A","B1","B2","B3","C1","C2","C3","D")
 keys <- c("Simulation","Pathway","Jurisdiction","Cost_Type")
 grid <- CJ(Simulation=ids,Pathway=paths,Jurisdiction=c("NYISO","QC","NB"),Cost_Type=c("Lower","Upper"))
 if(anyDuplicated(imports,by=keys)||anyNA(imports)||any(!is.finite(imports$NPV))||
    nrow(imports)!=nrow(grid)||nrow(fsetdiff(imports[,..keys],grid)))stop("Incomplete import-link coefficient cases")
 link <- imports[,.(Cost=mean(NPV)/1e9),by=.(Simulation,Pathway,Jurisdiction)]
 # 3. We use the sampled costs for each intertie when the run includes price draws.
 settings_file <- file.path(folder,"Totals/Cost_sampling_settings.csv")
 if(file.exists(settings_file)) {
  link <- fread(file.path(folder,"Totals/Import_link_draws.csv"))
  link[,Simulation:=as.character(Simulation)]
  expected <- unique(grid[,.(Simulation,Pathway,Jurisdiction)])
  if(anyNA(link)||any(!is.finite(link$Cost))||anyDuplicated(link,by=c("Simulation","Pathway","Jurisdiction"))||
     nrow(link)!=nrow(expected)||nrow(fsetdiff(link[,.(Simulation,Pathway,Jurisdiction)],expected)))stop("Incomplete sampled import links")
 }

 link <- dcast(link,Simulation+Pathway~Jurisdiction,value.var="Cost")
 setnames(link,c("Pathway","NYISO","QC","NB"),c("Dispatch_Pathway","Imports_NYISO","Imports_QC","Imports_NBSO"))
 other <- c("CAPEX","FOM","VOM","Fuel","GHG","Air_emissions","Unmet_demand","CAN_CAPEX","CAN_FOM","CAN_VOM","CAN_CH4")
 old_cols <- paste0(other,"_mean_bUSD")
 parts <- copy(totals[,c("Simulation","Pathway",old_cols),with=FALSE])
 setnames(parts,old_cols,other)
 parts[,`:=`(Simulation=as.character(Simulation),Dispatch_Pathway=sub("\\(.*","",Pathway))]
 parts <- merge(parts,link,by=c("Simulation","Dispatch_Pathway"),all.x=TRUE)
 if(anyNA(parts))stop("Missing import link in publication components")
 # 4. We replace only Québec purchases with Canadian hydropower costs in B3(2).
 parts[Pathway=="B3(2)",Imports_QC:=0]
 check <- copy(totals[,.(Simulation=as.character(Simulation),Pathway,Expected=Total_Costs_mean_bUSD,
  Expected_imports=Imports_mean_bUSD+CAN_Imports_adj_mean_bUSD)])
 check <- merge(check,parts,by=c("Simulation","Pathway"),all=TRUE)
 components <- c(other,"Imports_NYISO","Imports_QC","Imports_NBSO")
 if(anyNA(check)||max(abs(rowSums(check[,..components])-check$Expected))>1e-8||
    max(abs(check$Imports_NYISO+check$Imports_QC+check$Imports_NBSO-check$Expected_imports))>1e-8)
  stop("Publication components do not reconcile to original totals")
 parts[,Dispatch_Pathway:=NULL]
 parts[]
}

# 5. We export tables and figure inputs from the same cost run.
export_tables <- function(output) {
 dest <- file.path(output,"Publication tables");dir.create(dest,showWarnings=FALSE)
 # 6. We retain the simulation ID when we sum annual dispatch quantities.
 settings <- fread(file.path(output,"Run_settings.csv"))
 annual <- fread(file.path(settings$Final[1],"Yearly_Results.csv"))
 physical <- annual[,.(Demand_TWh=sum(Demand)/1e6,Existing_fossil_TWh=sum(Old_Fossil_Fuels_adj_TWh),
 New_gas_TWh=sum(New_Fossil_Fuel_TWh),Biomass_TWh=sum(Biomass_TWh),
 Shortage_TWh=sum(Calibrated_Shortage_TWh),Surplus_TWh=sum(Calibrated_Curtailments_TWh),
 CO2_million_short_tons=sum(CO2_tons)/1e6),by=.(Simulation,Pathway)]
# 7. We save these totals separately from the full annual dispatch summary.
 fwrite(physical,file.path(dest,"Cost_physical_totals_per_simulation.csv"))

 for(rate in c(.015,.02,.025)) {
  folder <- file.path(output,paste0("discount_",rate))
  if(!dir.exists(folder))next
  d <- fread(file.path(folder,"Totals/All_Costs_per_Simulation.csv"))
  # 8. We check that runs with sampled costs include the price records.
  if("Cost_sampling" %in% names(settings) && settings$Cost_sampling[1]=="bounded_coefficients_v1" &&
     !file.exists(file.path(folder,"Totals/Cost_sampling_settings.csv")))stop("Missing cost sampling records")
  display <- cost_components(d,folder)
  components <- setdiff(grep("_mean_bUSD$",names(d),value=TRUE),c("Total_Costs_mean_bUSD","B1_Diff_mean_bUSD"))
  long <- melt(d,id.vars=c("Simulation","Pathway"),measure.vars=c(components,"Total_Costs_mean_bUSD"),variable.name="Component",value.name="Cost_bUSD")
  summary <- long[,.(N=.N,Mean=mean(Cost_bUSD),SD=sd(Cost_bUSD),P05=quantile(Cost_bUSD,.05),P95=quantile(Cost_bUSD,.95)),by=.(Pathway,Component)]
  num <- switch(as.character(rate),"0.015"=10,"0.02"=11,"0.025"=12)
  fwrite(summary,file.path(dest,paste0("Table_S",num,".csv")))
  county <- fread(file.path(folder,"Components/County_costs_per_simulation.csv"))
  # 9. We check that county damages sum to each pathway’s total in every simulation.
  total_air <- d[,.(Simulation,Dispatch_Pathway=sub("\\(.*","",Pathway),Air=Air_emissions_mean_bUSD)]
  total_air <- unique(total_air)
  sum_air <- county[,.(County_air=sum(npv_total_air_emission_USD)/1e9),by=.(Simulation,Dispatch_Pathway=Pathway)]
  check_air <- merge(total_air,sum_air,by=c("Simulation","Dispatch_Pathway"),all=TRUE)
  if(anyNA(check_air)||max(abs(check_air$Air-check_air$County_air))>1e-8)stop("County and total air costs differ")
  if(any(county[,.(N=uniqueN(Simulation)),by=.(County,State,Pathway)]$N!=uniqueN(d$Simulation)))stop("Incomplete county simulation group")
  cs <- county[,.(N=.N,Mean_mUSD=mean(npv_total_air_emission_USD)/1e6,P05_mUSD=quantile(npv_total_air_emission_USD,.05)/1e6,P95_mUSD=quantile(npv_total_air_emission_USD,.95)/1e6),by=.(County,State,Pathway)]
  fwrite(cs,file.path(dest,paste0("Table_S",num+4,".csv")))
  if(rate==.02) {
   s8 <- fread(file.path(folder,"Components/AP4_source_mapping.csv"))
   # 10. We report AP3 rates for coarse particles and the published CO cost estimates separately.
   supplementary <- fread(file.path(folder,"Components/AP3_reference_coefficients.csv"))[,.(Facility_Unit.ID,AP3_PM10=PM10,Published_CO=CO)]
   s8 <- merge(s8,supplementary,by="Facility_Unit.ID",all.x=TRUE)
   fwrite(s8,file.path(dest,"Table_S8_existing_AP4_coefficients.csv"))
   # 11. We identify the existing units that supply proxy rates for new gas plants.
   new <- fread(file.path(folder,"Components/Facility_Level_Results_New.csv"))
   donor <- unique(new[,.(Facility_ID,Donor_unit=Facility_Unit.ID,State,County,NOx,SO2,PM2.5,VOC,AP3_PM10=PM10,CO)])
   donor[,Mapping:="Existing-location donor proxy for hypothetical new plant"]
   fwrite(donor,file.path(dest,"Table_S8_new_source_proxies.csv"))
   display_long <- melt(display,id.vars=c("Simulation","Pathway"),variable.name="Component",value.name="Cost_bUSD")
   s18 <- display_long[,.(N=.N,Mean=mean(Cost_bUSD),SD=sd(Cost_bUSD),P05=quantile(Cost_bUSD,.05),P95=quantile(Cost_bUSD,.95)),by=.(Pathway,Component)]
   fwrite(s18,file.path(dest,"Table_S18.csv"))
   pairs <- fread(file.path(output,"Paired_B1_summary.csv"))[Rate==.02]
   fwrite(pairs,file.path(dest,"Table_S19.csv"))
   # 12. We report unmet demand as a separate social cost and exclude it from direct costs.
   direct <- c("CAPEX_mean_bUSD","FOM_mean_bUSD","VOM_mean_bUSD","Fuel_mean_bUSD","Imports_mean_bUSD")
   t13 <- summary[Pathway=="B1"&Component %in% direct]
   t13[,Roadmap_mapping:="Pending category, price-year and cash-flow harmonization"]
   fwrite(t13,file.path(dest,"Table_S13_PHased_categories_PENDING_crosswalk.csv"))
   share_data <- merge(display,d[,.(Simulation=as.character(Simulation),Pathway,Total=Total_Costs_mean_bUSD)],by=c("Simulation","Pathway"))
   display_cols <- setdiff(names(display),c("Simulation","Pathway"))
   # 13. We divide each component’s covariance with total cost by the variance of total cost.
   shares <- share_data[,lapply(.SD,function(v)100*cov(v,Total)/var(Total)),by=Pathway,.SDcols=display_cols]
   if(uniqueN(d$Simulation)>1 && any(abs(rowSums(shares[,-1])-100)>1e-8))stop("Cost covariance identity failed")
   fwrite(shares,file.path(dest,"Figure_S6_covariance_shares.csv"))
   fig <- file.path(output,"Figure inputs");dir.create(fig,showWarnings=FALSE)
   # 14. We save the air pollution model, sampling method and simulation count with the figure inputs.
   meta <- list(n_simulations=uniqueN(d$Simulation),air_model=settings$Air_model[1],
    cost_sampling=if(file.exists(file.path(folder,"Totals/Cost_sampling_settings.csv")))"bounded_coefficients_v1" else "generation_CAPEX_FOM_only",
    data_status=if(uniqueN(d$Simulation)==1000L)"Final cost run; scientific review remains separate" else "Interim cost run")
   jsonlite::write_json(meta,file.path(fig,"Figure_input_metadata.json"),auto_unbox=TRUE,pretty=TRUE)
   fwrite(d,file.path(fig,"All_Costs_per_Simulation.csv"))
   fwrite(display,file.path(fig,"Cost_components.csv"))
   fwrite(county,file.path(fig,"County_costs_per_simulation.csv"))
  }
 }

}
