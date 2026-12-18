# 1. We prepare ATB rates, then run Modules 1 through 13 for each discount rate.
PROJECT_ROOT <- Sys.getenv("PHASED_ROOT", unset=getwd())
if (!file.exists(file.path(PROJECT_ROOT, "PHASED.command"))) stop("Set PHASED_ROOT to the repository root")
COST_HOME <- file.path(PROJECT_ROOT, "3 Total Costs", "9 Finalizing Costs")
COST_RUNS <- file.path(dirname(PROJECT_ROOT), "Results", "Cost runs")
DISPATCH_DIR <- Sys.getenv("PHASED_FINAL")
EXPECTED_SIMULATIONS <- if(isTRUE(getOption('phased.pilot'))) 1:10 else 1:1000
AIR_MODEL <- 'AP4_hybrid'
source(file.path(COST_HOME,'Support/2 Check dispatch and apply AP4.R'))
# 2. We use the same definitions for the cost tables and figures.
source(file.path(COST_HOME,'Support/5 Export tables.R'))
RATES <- c(0.015,0.02,0.025)
suppressPackageStartupMessages({library(data.table);library(dplyr);library(tidyr);library(lubridate);library(readxl)})
setDTthreads(4)
review_run_costs <- function(
  review_root=Sys.getenv("PHASED_ROOT", unset=getwd()),
  review_run, review_out, review_final_override=NULL, review_rates=c(0.015,0.02,0.025), review_resume=NULL) {
if(is.null(review_final_override)) stop('Provide a completed dispatch folder')
# 3. We check the dispatch tables before we calculate costs.
review_checked <- check_dispatch(review_final_override,EXPECTED_SIMULATIONS)
# 4. We use the retirement dates in the dispatch settings. We assume year-end retirement unless the run specifies January 1.
review_run_json <- file.path(review_final_override,"run.json")
review_retirement <- if (file.exists(review_run_json) &&
  any(grepl('"retirement_timing"[[:space:]]*:[[:space:]]*"start_of_year_BC"',readLines(review_run_json,warn=FALSE)))) {
  "start_of_year_BC"
} else "legacy_end"
review_original <- '__PROJECT_ROOT__'
review_cpi <- file.path(COST_HOME,'Inputs/CPIAUCSL_2000_to_2024-01-01.rds')
review_final <- normalizePath(review_final_override, mustWork=TRUE)
# 5. We check the saved files against their recorded checksums before we reuse any results.
review_done <- if(is.null(review_resume)) data.table() else fread(file.path(review_out,'Resume_steps.csv'))
if(nrow(review_done)) for(k in seq_len(nrow(review_done))) {
 stopifnot(file.exists(review_done$File[k]),unname(tools::md5sum(review_done$File[k]))==review_done$MD5[k])
}
dir.create(review_out,recursive=TRUE,showWarnings=FALSE)
# 6. We record warnings as they occur in the run log.
review_old_options<-options(warn=1, phased.cost_runner=TRUE, phased.sample_cost_ranges=TRUE, phased.air_model=AIR_MODEL);on.exit(options(review_old_options),add=TRUE)
review_log <- file(file.path(review_out,'execution.log'),open=if(is.null(review_resume))'wt' else 'at')
sink(review_log,split=TRUE);sink(review_log,type='message');on.exit({sink(type='message');sink();close(review_log)},add=TRUE)
cat('Final cost calculation: ',review_run,'\nResults: ',review_out,'\n')
# 7. We check annual coverage and add county codes to the facility records.
review_y <- review_checked$yearly
review_f <- review_checked$facility
review_c <- review_checked$coverage
fwrite(review_checked$heat_check,file.path(review_out,'Heat_input_aggregation.csv'))
rm(review_checked)
review_paths <- c('A','B1','B2','B3','C1','C2','C3','D')
stopifnot(setequal(review_y$Pathway,review_paths),setequal(unique(review_y$Simulation),EXPECTED_SIMULATIONS),
 nrow(review_y)==208L*length(EXPECTED_SIMULATIONS),!anyDuplicated(review_y,by=c('Simulation','Pathway','Year')),
 all(review_y$Year %in% 2025:2050),all(review_c$Hours==227904),all(review_c$Peak_balance_error<=0.005001))
review_county <- fread(file.path(COST_HOME,'Inputs/Unit_county_lookup.csv'))
stopifnot(!anyDuplicated(review_county$Facility_Unit.ID),all(review_f$Facility_Unit.ID %in% review_county$Facility_Unit.ID))
review_f[review_county, on='Facility_Unit.ID', `:=`(GEOID=i.GEOID,County=i.County)]
stopifnot(!anyNA(review_f))
if(is.null(review_resume))fwrite(review_f,file.path(review_out,'Yearly_Facility_Level_Results_County_added_in.csv'))
fwrite(review_c,file.path(review_out,'Coverage.csv'))
# 8. We release the facility table before we run the cost modules.
rm(review_f,review_y,review_c);gc()
review_timing <- list();review_manifest<-list()
for(review_rate in review_rates) {
review_folder <- file.path(review_out,paste0('discount_',review_rate));dir.create(review_folder,showWarnings=FALSE)
review_stage <- file.path(review_folder,'Sources');dir.create(review_stage,showWarnings=FALSE)
review_components <- file.path(review_folder,'Components');dir.create(review_components,showWarnings=FALSE)
review_totals <- file.path(review_folder,'Totals');dir.create(review_totals,showWarnings=FALSE)
review_replace <- function(x,a,b) gsub(a,b,x,fixed=TRUE)
# 9. We select only the numbered cost modules in folders 1 through 8.
module_dirs <- list.dirs(file.path(review_root,'3 Total Costs'),recursive=FALSE,full.names=TRUE)
module_dirs <- module_dirs[grepl('^[1-8] ',basename(module_dirs))]
review_files <- list.files(module_dirs,pattern='^[0-9]+_.*[.]R$',full.names=TRUE)
stopifnot(length(review_files)==13L)
for(review_i in 1:13){
 review_file <- review_files[startsWith(basename(review_files),paste0(review_i,'_'))]
 stopifnot(length(review_file)==1L)
 if(nrow(review_done) && any(review_done$Rate==review_rate & review_done$Step==review_i & review_done$File==review_file)) {
  cat('Reusing completed step',review_i,'at',review_rate,'after hash checks.\n');next
 }
 review_lines <- readLines(review_file,warn=FALSE)
 review_lines <- review_lines[!grepl('API KEY|fredr_set_key|^library[(]fredr[)]',review_lines)]
 if(review_i==13)review_lines<-review_lines[seq_len(grep('write.csv\\(All_Costs_final,',review_lines)[1])]
 review_text <- paste(review_lines,collapse='\n')
 # 10. We set the input and output paths for this discount rate.
 review_text <- review_replace(review_text,paste0(review_original,'/2 Generation Expansion Model/5 Dispatch Curve/4 Final Results/1 Comprehensive Days Summary Results/Yearly_Facility_Level_Results_County_added_in.csv'),file.path(review_out,'Yearly_Facility_Level_Results_County_added_in.csv'))
 review_text <- review_replace(review_text,paste0(review_original,'/2 Generation Expansion Model/5 Dispatch Curve/4 Final Results/1 Comprehensive Days Summary Results'),review_final)
 review_text <- review_replace(review_text,paste0(review_original,'/3 Total Costs/9 Total Costs Results'),review_components)
 review_text <- review_replace(review_text,paste0(review_original,'/4 External Data/NREL ATB/ATBe_2024.csv'),file.path(review_out,'Inputs/ATB_2024_numeric.csv'))
 review_text <- review_replace(review_text,paste0(review_original,"/"),paste0(review_root,"/"))
 review_text <- gsub('(?m)^cpi_data <- fredr\\([^\n]*',paste0('cpi_data <- readRDS(',dQuote(review_cpi,q=FALSE),')'),review_text,perl=TRUE)
 review_text <- gsub('(?m)^discount_rate <- [0-9.]+',paste0('discount_rate <- ',review_rate),review_text,perl=TRUE)
 endpoints <- switch(as.character(review_rate),'0.02'=c(212,2025,60267,308,4231,92996),'0.025'=c(130,1590,39972,205,3547,65635),'0.015'=c(360,2737,95210,482,5260,136799))
 stopifnot(length(endpoints)==6)
 for(j in 1:2) review_text <- gsub(paste0('(?m)^costs_',c(2025,2050)[j],' <- list[^\n]*'),sprintf('costs_%d <- list(CO2=%s*conversion_rate_2020_24,CH4=%s*conversion_rate_2020_24,N2O=%s*conversion_rate_2020_24)',c(2025,2050)[j],endpoints[3*j-2],endpoints[3*j-1],endpoints[3*j]),review_text,perl=TRUE)
 if(review_i==5)review_text<-review_replace(review_text,'detectCores()', '2L')
 review_input_paths <- regmatches(review_text,gregexpr('"/[^"\\n]+"',review_text))[[1]]
 review_input_paths <- gsub('^"|"$','',review_input_paths)
 review_input_paths <- review_input_paths[file.exists(review_input_paths) & !dir.exists(review_input_paths) & !startsWith(review_input_paths,review_out)]
 review_manifest[[length(review_manifest)+1L]]<-data.table(Rate=review_rate,Source=review_input_paths,MD5=unname(tools::md5sum(review_input_paths)))
 review_target <- file.path(review_stage,basename(review_file))
 cat('\nSTEP',review_i,basename(review_file),'\n');flush.console()
 review_start<-proc.time()[3]
 Sys.setenv(PHASED_COST_INPUT_DIR=review_components,PHASED_COST_OUTPUT_DIR=review_totals)
 review_env<-new.env(parent=globalenv());review_env$review_eval_env<-review_env
 # 11. We pass the project folder to the AP4 helper so it can find the damage rates.
 review_env$review_root<-review_root
 review_text<-review_replace(review_text,'assign(name, dt, envir = .GlobalEnv)','assign(name, dt, envir = review_eval_env)')
 writeLines(c('# We set the input paths, valuation settings and output paths for this run.',review_text),review_target)
 # 12. We run each module in a separate R session to limit memory use.
 review_child <- tempfile(fileext='.R')
 review_child_lines <- c(
  sprintf('Sys.setenv(PHASED_RETIREMENT_TIMING="%s")',review_retirement),
  sprintf('options(phased.cost_runner=TRUE,phased.sample_cost_ranges=TRUE,phased.air_model=%s)',dQuote(AIR_MODEL,q=FALSE)),
  'data.table::setDTthreads(4L)',
  paste0('review_root <- ',dQuote(review_root,q=FALSE)),
  'review_eval_env <- globalenv()',
  paste0('source(',dQuote(file.path(COST_HOME,'Support/2 Check dispatch and apply AP4.R'),q=FALSE),')'),
  paste0('source(',dQuote(review_target,q=FALSE),')'))
 if(review_i!=13) review_child_lines <- c(review_child_lines,
  'audit_names <- intersect(c("mean_ratios","mean_ratios_USA","Fossil_Fuels_NPC_new","selected_cols","Yearly_Results","BFL_costs_pathway_B3","Hydropower"),ls(globalenv()))',
  paste0('saveRDS(mget(audit_names,envir=globalenv()),',dQuote(file.path(review_stage,paste0(review_i,'_audit.rds')),q=FALSE),')'))
 writeLines(review_child_lines,review_child)
 review_status <- system2(file.path(R.home('bin'),'Rscript'),shQuote(review_child))
 unlink(review_child)
 if(review_status!=0)stop('Component ',review_i,' failed at rate ',review_rate,'; completed steps remain in ',review_out)
 review_elapsed<-unname(proc.time()[3]-review_start)
 review_timing[[length(review_timing)+1L]]<-data.table(Rate=review_rate,Step=review_i,Seconds=review_elapsed)
 review_manifest[[length(review_manifest)+1L]]<-data.table(Rate=review_rate,Source=review_file,MD5=unname(tools::md5sum(review_file)))
 cat('Elapsed seconds:',review_elapsed,'\n')
 rm(review_env);gc()
}

review_x <- fread(file.path(review_totals,'All_Costs_per_Simulation.csv'))
stopifnot(nrow(review_x)==9L*length(EXPECTED_SIMULATIONS),uniqueN(review_x$Pathway)==9L,!anyNA(review_x))
review_numeric<-names(review_x)[vapply(review_x,is.numeric,logical(1))]
stopifnot(all(vapply(review_x[,..review_numeric],function(x)all(is.finite(x)),logical(1))))
cat('PASS: all nine cost presentations are complete and finite. Scientific review remains required.\n')
}
fwrite(rbindlist(review_timing),file.path(review_out,'Execution_times.csv'))
fwrite(rbindlist(review_manifest),file.path(review_out,'Cost_source_manifest.csv'))
# 13. We record the damage model, cost assumptions and input checksums.
fwrite(data.table(Air_model=AIR_MODEL,Cost_sampling="bounded_coefficients_v1",ATB_price_basis="2022_to_January2024_CPI",Expected_simulations=length(EXPECTED_SIMULATIONS),Rates=paste(review_rates,collapse=";"),Final=review_final),file.path(review_out,'Run_settings.csv'))
review_inputs<-c(file.path(review_root,"3 Total Costs/8 Total Costs/Cost_coefficient_sampling.R"),file.path(COST_HOME,'Support/5 Export tables.R'),
file.path(COST_HOME,'Support/2 Check dispatch and apply AP4.R'),
file.path(review_root,'2 Generation Expansion Model/2 Generation/2 Fossil Generation/1 Existing Fossil Fuels/1 Fossil Fuels Facilities Data/Fossil_Fuel_Facilities_Data.csv'),
file.path(review_root,'4 External Data/U.S. EPA CAMPD/States Historical and Simulated Data/USA/Facilities_Data_USA.csv'),
file.path(review_root,'3 Total Costs/5 Air Pollutant Emissions Costs/AP4 factors',c('egu_point_USD2020_per_metric_tonne.csv','non_egu_point_USD2020_per_metric_tonne.csv')),
list.files(review_final,full.names=TRUE),review_cpi,file.path(COST_HOME,'Inputs/Unit_county_lookup.csv'),file.path(review_out,'Inputs/ATB_2024_numeric.csv'))
fwrite(data.table(File=review_inputs,MD5=unname(tools::md5sum(review_inputs))),file.path(review_out,'Input_manifest.csv'))
review_analysis_env<-new.env(parent=globalenv());sys.source(file.path(COST_HOME,'Support/3 Check annual totals.R'),envir=review_analysis_env)
review_analysis_env$check_annual_totals(review_out,review_final,review_rates)
source(file.path(COST_HOME,"Support/4 Summarize costs.R"),local=TRUE)
review_full_cost_report(review_out)
export_tables(review_out)
writeLines(c(paste('COST CALCULATIONS AND ANNUAL CHECKS COMPLETED;',AIR_MODEL,'; SCIENTIFIC AND HOURLY VALIDATION ARE SEPARATE.'),
paste(length(EXPECTED_SIMULATIONS),'paired dispatch simulations. We use the submitted annual dispatch tables and the unit county lookup.')),file.path(review_out,'COMPLETE.txt'))
cat('Completed. Open ',file.path(review_out,'Evaluation.md'),'\n',sep='')
invisible(review_out)
}

# 14. We prepare the ATB cost data and check that each required value is finite.
if(!isTRUE(getOption('phased.load_only',FALSE))) {
 # 15. We check that the required files exist before we read the dispatch results.
 stopifnot(all(file.exists(file.path(DISPATCH_DIR,c('Yearly_Results.csv','Yearly_Facility_Level_Results.csv','Coverage_and_accounting.csv','Yearly_Results_Shortages.csv','SUMMARY_COMPLETE.txt')))))
 # 16. We keep generated inputs with the run that used them.
 resume_run <- Sys.getenv('PHASED_COST_RESUME',unset='')
 run_name <- paste0('final',length(EXPECTED_SIMULATIONS),'_AP4')
 review_out <- if (nzchar(resume_run)) normalizePath(resume_run,mustWork=TRUE) else
   file.path(COST_RUNS,paste0(run_name,'_',format(Sys.time(),'%Y%m%d_%H%M%S')))
 if (!nzchar(resume_run) && dir.exists(review_out)) stop("Cost run already exists: ",review_out)
 dir.create(file.path(review_out,'Inputs'),recursive=TRUE,showWarnings=FALSE)
 source_atb <- file.path(PROJECT_ROOT,'4 External Data/NREL ATB/2024-ATBe.csv')
 stopifnot(file.exists(source_atb))
 atb_data <- fread(source_atb);atb_data[,value:=suppressWarnings(as.numeric(value))]
 # 17. We use the CPI to convert ATB costs from 2022 dollars to January 2024 dollars.
 cpi_atb <- as.data.table(readRDS(file.path(COST_HOME,'Inputs/CPIAUCSL_2000_to_2024-01-01.rds')))
 atb_price_factor <- mean(cpi_atb[year(date)==2024,value])/mean(cpi_atb[year(date)==2022,value])
 stopifnot(is.finite(atb_price_factor),atb_price_factor>1,atb_price_factor<1.2)
 atb_data[core_metric_parameter %in% c('CAPEX','Fixed O&M','Variable O&M','Fuel'),value:=value*atb_price_factor]
 stopifnot(!anyNA(atb_data[core_metric_parameter %in% c('CAPEX','Fixed O&M','Variable O&M','Fuel'),value]))
 # 18. We copy each 2030 large nuclear operating and fuel rate into the missing years 2025 through 2029.
 nuclear_2030 <- atb_data[technology=="Nuclear" & techdetail=="Nuclear - Large" &
   core_metric_variable==2030 & core_metric_parameter %in% c("Fixed O&M","Variable O&M","Fuel")]
 stopifnot(nrow(nuclear_2030)>0L)
 for (yr in 2025:2029) {
   if (!nrow(atb_data[technology=="Nuclear" & techdetail=="Nuclear - Large" & core_metric_variable==yr &
       core_metric_parameter %in% c("Fixed O&M","Variable O&M","Fuel")]))
     atb_data <- rbind(atb_data,copy(nuclear_2030)[,core_metric_variable:=yr])
 }
 fwrite(atb_data,file.path(review_out,'Inputs/ATB_2024_numeric.csv'))
 fwrite(data.table(File=source_atb,MD5=unname(tools::md5sum(source_atb)),Transformation='Numeric conversion and 2022-to-January-2024 CPI conversion for monetary coefficients',Source_dollar_year=2022,Factor=atb_price_factor,Source_documentation='https://atb.nrel.gov/electricity/2024/index'),file.path(review_out,'Inputs/ATB_provenance.csv'))
 # 19. We apply the matching greenhouse gas values at each discount rate.
 cost_run <- review_run_costs(review_run=run_name,review_out=review_out,review_root=PROJECT_ROOT,review_final_override=DISPATCH_DIR,review_rates=RATES,review_resume=if(nzchar(resume_run))resume_run else NULL)
 dir.create(COST_RUNS,recursive=TRUE,showWarnings=FALSE)
 writeLines(cost_run,file.path(COST_RUNS,'Last_output.txt'))
}
