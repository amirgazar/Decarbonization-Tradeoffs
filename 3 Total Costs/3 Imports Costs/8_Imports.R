if (!isTRUE(getOption("phased.cost_runner", FALSE))) stop("Start with 1 Run costs.R.")
# 1. We load the packages for electricity purchases.
library(data.table)
library(readxl)

# 2. We discount annual purchases to the base year.
calculate_npv <- function(dt, rate, base_year, col) {
  npv <- sum(dt[[col]] / (1 + rate)^(dt[['Year']] - base_year))
  return(npv)
}

discount_rate <- 0.025
base_year <- 2024

# 3. We read the intertie schedules from the pathway workbook.
file_path <- "__PROJECT_ROOT__/1 Decarbonization Pathways/Decarbonization_Pathways.xlsx"
sheet_names <- excel_sheets(file_path)
data_tables <- list()
# 4. We use the sheet name to identify each pathway.
for (sheet in sheet_names) {
  sheet_data <- as.data.table(read_excel(file_path, sheet = sheet))
  sheet_data[, Pathway := sheet]
  data_tables[[sheet]] <- sheet_data
}
decarbonization_pathways <- rbindlist(data_tables, fill = TRUE)
setorder(decarbonization_pathways, Pathway, Year)

# 5. We calculate annual intertie additions separately from purchase prices.
import_columns <- c("Imports QC", "Imports NYISO", "Imports NBSO")
for (col in import_columns) {
  new_col_name <- paste0("new_capacity_", gsub(" ", "_", col))
  decarbonization_pathways[, (new_col_name) := get(col) - shift(get(col), 1, type = "lag"), by = Pathway]
  decarbonization_pathways[is.na(get(new_col_name)), (new_col_name) := 0]
}

decarbonization_pathways[, new_capacity := round(new_capacity_Imports_QC + new_capacity_Imports_NYISO + new_capacity_Imports_NBSO, 2)]
Imports_Capacity <- decarbonization_pathways[, total_capacity := round(`Imports QC` + `Imports NYISO` + `Imports NBSO`, 2)]
Imports_Capacity <- Imports_Capacity[, .(Year, Pathway, Imports_QC = `Imports QC`, Imports_NYISO = `Imports NYISO`, Imports_NB = `Imports NBSO`, total_capacity)]

# 6. We express electricity prices in January 2024 USD per MWh.
# 7. We use the same range for all three jurisdictions and draw a separate price for each.
# 8. We use Calder et al. (2022), doi:10.1021/acs.est.2c06221, and New York State Energy Plan (2025), Vol. II, Electricity, Table 1.
lower_Imports <- 25
upper_Imports <- 90

# 9. We read delivered imports from the annual dispatch results.
file_path <- "__PROJECT_ROOT__/2 Generation Expansion Model/5 Dispatch Curve/4 Final Results/1 Comprehensive Days Summary Results/Yearly_Results.csv"
output_path <- "__PROJECT_ROOT__/3 Total Costs/9 Total Costs Results"

Yearly_Results <- as.data.table(fread(file_path))

# 10. We convert prices to USD per TWh without scaling them by transmission capacity.
Imports_Capacity[, `:=`(
  QC_USD_TWh_lower    = lower_Imports * 1e6,
  QC_USD_TWh_upper    = upper_Imports * 1e6,
  NB_USD_TWh_lower    = lower_Imports * 1e6,
  NB_USD_TWh_upper    = upper_Imports * 1e6,
  NYISO_USD_TWh_lower = lower_Imports * 1e6,
  NYISO_USD_TWh_upper = upper_Imports * 1e6
)]

# 11. We apply the same Québec price to contract and spot deliveries.
keys <- c("Year","Pathway")
stopifnot(!anyDuplicated(Imports_Capacity,by=keys),!anyDuplicated(Yearly_Results,by=c("Simulation",keys)))
joined <- merge(Yearly_Results,Imports_Capacity,by=keys,all.x=TRUE)
joined[,QC_TWh:=Calibrated_Spot_Market_Imports_HQ_TWh+Calibrated_Long_Term_Imports_HQ_TWh]
energy_cols <- c(QC="QC_TWh",NYISO="Calibrated_Import_NYISO_TWh",NB="Calibrated_Import_NBSO_TWh")
rows <- list()
for(jurisdiction in names(energy_cols))for(cost_type in c("Lower","Upper")) {
 rate_col<-paste0(jurisdiction,"_USD_TWh_",tolower(cost_type));energy_col<-energy_cols[[jurisdiction]]
 if(any(!is.finite(joined[[rate_col]]))||any(!is.finite(joined[[energy_col]])))stop("Missing import quantities or coefficients")
 part<-joined[,.(NPV=sum(get(energy_col)*get(rate_col)/(1+discount_rate)^(Year-base_year))),by=.(Simulation,Pathway)]
 part[,`:=`(Jurisdiction=jurisdiction,Cost_Type=cost_type)]
 rows[[length(rows)+1L]]<-part
}
# 12. We keep zero costs so each intertie has both price bounds.
combined_npvs<-rbindlist(rows,use.names=TRUE)
setcolorder(combined_npvs,c("Simulation","Pathway","Jurisdiction","Cost_Type","NPV"))
fwrite(combined_npvs,file.path(output_path,"Imports.csv"))
