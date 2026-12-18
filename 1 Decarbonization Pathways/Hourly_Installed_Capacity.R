library(readxl)
library(data.table)
library(lubridate)

# 1. We read one sheet per pathway and use the sheet name as the pathway code.
file_path <- file.path(Sys.getenv("PHASED_ROOT", unset=getwd()), "1 Decarbonization Pathways/Decarbonization_Pathways.xlsx")

sheet_names <- excel_sheets(file_path)

data_tables <- list()

for (sheet in sheet_names) {
  sheet_data <- as.data.table(read_excel(file_path, sheet = sheet))

  sheet_data[, Pathway := sheet]

  data_tables[[sheet]] <- sheet_data
}

combined_data <- rbindlist(data_tables, fill = TRUE)

years <- unique(as.numeric(combined_data$Year))
start_year <- min(years, na.rm = TRUE)
end_year <- max(years, na.rm = TRUE)

# 2. We repeat the annual capacities for every hour, including February 29 in leap years.
date_seq <- seq.Date(
  from = as.Date(paste0(start_year, "-01-01")),
  to = as.Date(paste0(end_year, "-12-31")),
  by = "day"
)

base_table <- data.table(
  Date = rep(date_seq, each = 24),
  Hour = rep(1:24, times = length(date_seq))
)

base_table[, DayLabel := yday(Date)]
base_table[, Year := year(Date)]

final_table <- merge(
  base_table,
  combined_data,
  by = "Year",
  all.x = TRUE,
  allow.cartesian = TRUE
)

# 3. We use the first Québec import capacity in 2024 as the spot market limit.
spot_capacity <- final_table[Year == 2024, unique(`Imports QC`)]
spot_capacity <- spot_capacity[1]

# 4. We use up to that limit for spot imports and assign the remaining capacity to long-term contracts.
final_table[, Spot_Market_QC_Imports := ifelse(`Imports QC` < spot_capacity, `Imports QC`, spot_capacity)]
final_table[, Long_Term_QC_Imports := ifelse(`Imports QC` > spot_capacity, `Imports QC` - spot_capacity, 0)]

setnames(final_table,
         old = c("Nuclear", "Hydropower", "Biomass", "Solar", "Onshore Wind", "Offshore Wind",
                 "SMR", "New NG", "Imports QC", "Imports NBSO", "Imports NYISO", "Storage",
                 "Spot_Market_QC_Imports", "Long_Term_QC_Imports"),
         new = c("Nuclear_MW", "Hydropower_MW", "Biomass_MW", "Solar_MW", "Onshore_Wind_MW", "Offshore_Wind_MW",
                 "SMR_MW", "New_NG_MW", "Imports_HQ_MW", "Imports_NBSO_MW", "Imports_NYISO_MW", "Storage_MW",
                 "Spot_Market_Imports_HQ_MW", "Long_Term_Imports_HQ_MW"))

# 5. We write the hourly table next to the pathway workbook for local dispatch.
output_file_path <- file.path(dirname(file_path), "Hourly_Installed_Capacity.csv")
fwrite(final_table, output_file_path)
