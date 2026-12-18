# 1. We rebuild profiles from the extracted hours and leave the fleet and rate files intact.
suppressPackageStartupMessages(library(data.table))
setDTthreads(2L)
args <- commandArgs(trailingOnly=TRUE)
stopifnot(length(args)==1L, file.exists(args[1]))
out <- dirname(normalizePath(args[1]))
audit_path <- file.path(out,"Profile_audit.csv")
artifact_path <- file.path(out,"Fossil_proxy_profiles.rds")
if (file.exists(audit_path) || file.exists(artifact_path))
  stop("Use a new folder for the extracted data and rebuild outputs")
site <- "../../../../../4 External Data/U.S. EPA CAMPD/States Historical and Simulated Data/USA/Facilities_Data_USA.csv"
fleet_path <- "../1 Fossil Fuels Facilities Data/Fossil_Fuel_Facilities_Data.csv"
fleet <- fread(file=fleet_path)[Retirement_year>=2025L]
missing <- fleet[is.na(min_gen_MW) & is.na(max_gen_MW)]
diesel <- missing[Primary_Fuel_Type=="Diesel Oil" & Unit_Type=="Combustion turbine"]
wood <- missing[Facility_Unit.ID=="51026_1"]
donor <- fread(file=site)[Facility_Unit.ID==wood$Similar_Facility_Unit_ID]
stopifnot(nrow(missing)==8L,nrow(diesel)==7L,nrow(wood)==1L,nrow(donor)==1L,
          donor$Primary_Fuel_Type==wood$Primary_Fuel_Type,donor$Unit_Type==wood$Unit_Type,
          donor$Estimated_NameplateCapacity_MW==49.9,wood$Estimated_NameplateCapacity_MW==20)
src <- fread(file=args[1],na.strings=c("","NA"))
src[,DayLabel:=as.integer(format(as.IDate(Date),"%j"))]
stopifnot(!anyDuplicated(src,by=c("Date","Hour","Source_ID")),!anyNA(src$DayLabel),
          all(src$Hour %in% 1:24),setequal(src$Source_ID,c(diesel$Facility_Unit.ID,donor$Facility_Unit.ID)))
# 2. We assign zero to missing fuel or power observations only during a recorded shutdown.
thermal <- src[Source_ID %in% diesel$Facility_Unit.ID]
ix <- match(thermal$Source_ID,diesel$Facility_Unit.ID)
stopifnot(all(is.na(thermal$Gross_MW)),all(diesel$mean_HI_mmBtu_per_MW>0),
          !any(thermal$Op_hours==0 & thermal$Heat_MMBtu>0,na.rm=TRUE))
thermal[,Power_MW:=diesel$Estimated_NameplateCapacity_MW[ix]]
thermal[,MWh:=fifelse(Op_hours==0,0,pmin(Power_MW*Op_hours,
                   Heat_MMBtu/diesel$mean_HI_mmBtu_per_MW[ix]))]
stopifnot(thermal[Op_hours>0,all(is.finite(MWh) & MWh>0)],thermal[Op_hours==0,all(MWh==0)])
thermal <- thermal[is.finite(MWh)]
# 3. We compare output on a per-MW basis for the two 25.5 MW diesel peers and the 23.2 MW recipients.
peers <- thermal[Source_ID %in% c("3754_CT1","3754_CT2")]
bio <- src[Source_ID==donor$Facility_Unit.ID]
bio[,MWh:=wood$Estimated_NameplateCapacity_MW *
      pmax(0,pmin(1,fifelse(Op_hours==0,0,Gross_MW/donor$Estimated_NameplateCapacity_MW)))]
stopifnot(bio[Op_hours==0,all(is.na(Gross_MW) | Gross_MW==0)])
bio <- bio[is.finite(MWh)]
# 4. We retain the existing percentile grid and the model's day-of-year and hour labels.
grid <- CJ(DayLabel=1:366,Hour=1:24)
probs <- (1:99)/100
fields <- paste0("Gen_",1:99)
tables <- vector("list",nrow(missing))
for (i in seq_len(nrow(missing))) {
  id <- missing$Facility_Unit.ID[i]
  cap <- missing$Estimated_NameplateCapacity_MW[i]
  if (id==wood$Facility_Unit.ID) {
    samples <- bio[,.(DayLabel,Hour,MWh,Method="Scaled wood stoker")]
  } else {
    samples <- thermal[Source_ID==id,.(DayLabel,Hour,MWh,Method="Unit heat input")]
  }
  gaps <- grid[!samples,on=.(DayLabel,Hour)]
  if (nrow(gaps)) {
    stopifnot(id %in% c("56189_4","56189_5","56189_7"))
    supplement <- peers[gaps,on=.(DayLabel,Hour),nomatch=0,
                        .(DayLabel,Hour,MWh=cap*MWh/Power_MW,Method="Penny Lane diesel peers")]
    samples <- rbind(samples,supplement)
  }
  stopifnot(all(is.finite(samples$MWh)),all(samples$MWh>=0 & samples$MWh<=cap+1e-9))
  # 5. We use R type 7 quantiles to match the existing profiles and retain measured downtime.
  q <- samples[,.(N=.N,Method=first(Method),
       Quantiles=list(if(max(MWh)==0) numeric(99L) else quantile(MWh,probs,type=7,names=FALSE))),
       by=.(DayLabel,Hour)]
  setorder(q,DayLabel,Hour)
  stopifnot(nrow(q)==8784L,all(q$N>0L))
  m <- do.call(rbind,q$Quantiles)
  colnames(m) <- fields
  tables[[i]] <- cbind(q[,.(DayLabel,Hour,Facility_Unit.ID=id,Method,N)],as.data.table(m))
}
x <- rbindlist(tables)
x[,expected_MWh:=rowMeans(.SD),.SDcols=fields]
x[,ceiling_MWh:=Gen_99]
audit <- x[,.(Slots=.N,Min_samples=min(N),Max_samples=max(N),Slots_positive_P99=sum(Gen_99>0),
              Maximum_MW=max(Gen_99),Mean_sampled_MWh=mean(expected_MWh)),by=.(Facility_Unit.ID,Method)]
audit <- merge(audit,missing[,.(Facility_Unit.ID,Facility_Name,Estimated_NameplateCapacity_MW,
    Retirement_year,mean_HI_mmBtu_per_MW)],by="Facility_Unit.ID")
fwrite(audit,audit_path)
artifact <- list(version="heat_and_wood_v1",fleet_md5=unname(tools::md5sum(fleet_path)),
                 slots=x[,.(Facility_Unit.ID,DayLabel,Hour,Method,N)],
                 profiles=x[,c("DayLabel","Hour","Facility_Unit.ID",fields),with=FALSE])
stopifnot(nrow(artifact$profiles)==70272L,all(audit$Maximum_MW>0))
saveRDS(artifact,artifact_path,version=2,compress="gzip")
print(audit[,.(Facility_Unit.ID,Method,Slots,Slots_positive_P99,Maximum_MW)])
