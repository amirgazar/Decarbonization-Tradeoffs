library(httr)
library(jsonlite)
library(arrow)
library(dplyr)
library(stringr)
library(tools)
library(data.table)

base_dir <- file.path(Sys.getenv("PHASED_ROOT", unset=getwd()), "4 External Data/U.S. EPA CAMPD")

stateCodes <- c("AK", "AL", "AR", "AZ", "CA", "CO", "CT", "DC", "DE", "FL",
                "GA", "HI", "IA", "ID", "IL", "IN", "KS", "KY", "LA", "MA",
                "MD", "ME", "MI", "MN", "MO", "MS", "MT", "NC", "ND", "NE",
                "NH", "NJ", "NM", "NV", "NY", "OH", "OK", "OR", "PA", "PR",
                "RI", "SC", "SD", "TN", "TX", "UT", "VA", "VT", "WA", "WI",
                "WV", "WY")

# 1. We check annual file coverage for each state.
expected_years <- 1995:2024

apiKEY <- Sys.getenv("EPA_API_KEY")
if (!nzchar(apiKEY)) stop("Set EPA_API_KEY before checking the CAMPD inventory")
apiUrlBase <- "https://api.epa.gov/easey"
bucketUrlBase <- "https://api.epa.gov/easey/bulk-files/"

# 2. We retrieve the EPA file inventory once for all states.
servicesUrl <- paste0(apiUrlBase, "/camd-services/bulk-files?API_KEY=", apiKEY)
res <- GET(servicesUrl)
if (res$status_code > 399) {
  stop("Error retrieving bulk files from API. Status code: ", res$status_code)
}
bulkFiles <- fromJSON(rawToChar(res$content))
bulkFiles$lastUpdated <- strftime(bulkFiles$lastUpdated, "%Y-%m-%dT%H:%M:%S")

for (stateCode in stateCodes) {
  cat("=============================================\n")
  cat("Processing state:", stateCode, "\n")

  state_dir <- file.path(base_dir, stateCode)

  # 3. We check the same state and year files that we use to prepare hourly profiles.
  yearly_dir <- file.path(state_dir, "Yearly")
  if (!dir.exists(yearly_dir)) {
    cat("No annual emissions directory for", stateCode, "at", yearly_dir, "\n")
    next
  }
  paths <- file.path(yearly_dir, paste0("Hourly_Emissions_", stateCode, "_", expected_years, ".parquet"))
  # 4. We inspect the date column so an empty or mislabeled file cannot pass the coverage check.
  has_year <- vapply(seq_along(paths), function(i) {
    if (!file.exists(paths[i])) return(FALSE)
    dates <- arrow::read_parquet(paths[i], col_select = "Date")$Date
    if (!length(dates)) return(FALSE)
    years <- unique(lubridate::year(as.Date(dates)))
    if (length(years) != 1L || is.na(years) || years != expected_years[i])
      stop("Check the dates in ", paths[i])
    TRUE
  }, logical(1))
  years_present <- expected_years[has_year]
  missing_years <- setdiff(expected_years, years_present)

  cat("Years present for", stateCode, ":", years_present, "\n")
  cat("Missing years for", stateCode, ":", missing_years, "\n")

  # 5. We request hourly emissions only for missing years.
  if (length(missing_years) > 0) {
    for (year_missing in missing_years) {
      cat("-------------------------------------------------\n")
      cat("Processing missing year:", year_missing, "for state:", stateCode, "\n")

      files_for_year <- bulkFiles[
        bulkFiles$metadata$dataType == "Emissions" &
          bulkFiles$metadata$dataSubType == "Hourly" &
          bulkFiles$metadata$stateCode == stateCode &
          as.numeric(bulkFiles$metadata$year) == year_missing, ]

      if (nrow(files_for_year) == 0) {
        cat("No bulk file available for", stateCode, "in year", year_missing, "\n")
        next
      }

      emissions_year_data <- data.frame()

      for (i in 1:nrow(files_for_year)) {
        s3Path <- files_for_year[i, "s3Path"]
        fileUrl <- paste0(bucketUrlBase, s3Path)
        cat("Downloading file for", stateCode, "year", year_missing, ":", fileUrl, "\n")

        temp_file <- tempfile(fileext = paste0(".", file_ext(s3Path)))

        tryCatch({
          resp <- GET(fileUrl, write_disk(temp_file, overwrite = TRUE), timeout(600))
          if (resp$status_code != 200) {
            stop("File download failed with status code: ", resp$status_code)
          }

          ext <- tolower(file_ext(s3Path))
          if (ext == "csv") {
            tempData <- read.csv(temp_file)
          } else if (ext == "parquet") {
            tempData <- read_parquet(temp_file)
          } else {
            stop("Unsupported file format: ", ext)
          }

          emissions_year_data <- bind_rows(emissions_year_data, tempData)

        }, error = function(e) {
          cat("Error downloading/reading file for", stateCode, "year", year_missing, ":", fileUrl, "\n")
          print(e)
        }, finally = {
          unlink(temp_file)
        })
      }

      # 6. We write a separate Parquet file for each year recovered.
      if (nrow(emissions_year_data) > 0) {
        output_file <- paths[match(year_missing, expected_years)]
        write_parquet(emissions_year_data, output_file)
        cat("Saved emissions data for", stateCode, "year", year_missing, "to", output_file, "\n")
      } else {
        cat("No data retrieved for", stateCode, "year", year_missing, "\n")
      }
    }
  } else {
    cat("No missing years for", stateCode, "\n")
  }

  cat("Completed processing for state:", stateCode, "\n")
}
