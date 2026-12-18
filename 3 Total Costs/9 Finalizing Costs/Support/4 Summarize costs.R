# 1. We check that the components sum to each total and compare each pathway with B1 in the same simulation.
review_full_cost_report <- function(output) {
 suppressPackageStartupMessages(library(data.table))
 components <- c('CAPEX','FOM','VOM','Fuel','Imports','GHG','Air_emissions','Unmet_demand','CAN_Imports_adj','CAN_CAPEX','CAN_FOM','CAN_VOM','CAN_CH4')
 rows<-list();pairs<-list();component_spreads<-list()
 for(folder in list.dirs(output,recursive=FALSE,full.names=TRUE)) {
  if(!startsWith(basename(folder),'discount_'))next
  rate<-as.numeric(sub('discount_','',basename(folder),fixed=TRUE))
  d<-fread(file.path(folder,'Totals/All_Costs_per_Simulation.csv'))
  cols<-paste0(components,'_mean_bUSD');stopifnot(all(cols %in% names(d)),!anyDuplicated(d,by=c('Simulation','Pathway')),!anyNA(d))
  err<-max(abs(rowSums(d[,..cols])-d$Total_Costs_mean_bUSD));stopifnot(err<1e-8)
  ids<-unique(d[Pathway=='B1',Simulation]);stopifnot(all(d[,.(OK=setequal(Simulation,ids)),by=Pathway]$OK))
  summary<-d[,.(N=.N,Mean=mean(Total_Costs_mean_bUSD),SD=sd(Total_Costs_mean_bUSD),P05=quantile(Total_Costs_mean_bUSD,.05),P95=quantile(Total_Costs_mean_bUSD,.95)),by=Pathway];summary[,Rate:=rate];rows[[length(rows)+1L]]<-summary
  b<-d[Pathway=='B1',.(Simulation,B1=Total_Costs_mean_bUSD)]
  a<-merge(d,b,by='Simulation');a[,Difference:=Total_Costs_mean_bUSD-B1]
  ps<-a[,.(N=.N,Mean=mean(Difference),SD=sd(Difference),P05=quantile(Difference,.05),P95=quantile(Difference,.95),Lower_than_B1=sum(Difference<0),Independent_SD=sqrt(var(Total_Costs_mean_bUSD)+var(B1)),Correlation_with_B1=cor(Total_Costs_mean_bUSD,B1)),by=Pathway]
  ps[Pathway=='B1',`:=`(Independent_SD=NA_real_,Correlation_with_B1=1)];ps[,Rate:=rate];pairs[[length(pairs)+1L]]<-ps
  long<-melt(d,id.vars=c('Simulation','Pathway'),measure.vars=cols,variable.name='Component',value.name='Cost');long[,Component:=sub('_mean_bUSD','',Component,fixed=TRUE)]
  ss<-long[,.(N=.N,Mean=mean(Cost),SD=sd(Cost)),by=.(Pathway,Component)];ss[,Rate:=rate];component_spreads[[length(component_spreads)+1L]]<-ss
  can<-fread(file.path(folder,'Components/CAPEX_FOM_CAN_Hydro.csv'));ch4<-fread(file.path(folder,'Components/CH4_CAN_Hydro.csv'))
  stopifnot(nrow(can)==2*length(ids),setequal(can$Simulation,ids),nrow(ch4)==length(ids),setequal(ch4$Simulation,ids))
  cat('Verified',rate,':',nrow(d),'cost presentations, maximum additive error',err,'billion USD\n')
 }
 fwrite(rbindlist(rows),file.path(output,'Total_cost_summary.csv'));fwrite(rbindlist(pairs),file.path(output,'Paired_B1_summary.csv'));fwrite(rbindlist(component_spreads),file.path(output,'Component_uncertainty.csv'))
 writeLines(c('# Cost evaluation','',
 sprintf('We use results from all 13 modules at rates %s for %d paired simulations. Execution_times.csv lists the modules run in this calculation.',paste(sort(unique(rbindlist(rows)$Rate)),collapse=', '),length(ids)),
 'We keep the simulation ID when we combine Canadian costs. We use facility records to assign each unit to a county.',
 'We use Québec deliveries to estimate hydro capacity and sample electricity purchases at $25 to $90/MWh per jurisdiction.',
 'We multiply methane carbon by 16/12 to convert it to methane mass in Module 12.',
 'The tables report empirical simulation ranges. They do not quantify uncertainty in demand, gas and coal prices, AP4 coefficients or pollution controls.',
 'We check annual costs separately from hourly dispatch.'),file.path(output,'Evaluation.md'))
}
