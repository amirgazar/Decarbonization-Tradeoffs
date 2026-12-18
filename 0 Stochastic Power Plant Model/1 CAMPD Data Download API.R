library(httr)
library(jsonlite)
library(data.table)
library(dplyr)
library(stringr)
library(arrow)
library(tools)

# 1. We record each request and its outcome in the CAMPD log.
campd_root <- file.path(Sys.getenv("PHASED_ROOT", unset=getwd()), "4 External Data/U.S. EPA CAMPD")
log_file <- file.path(campd_root, "process_log.txt")

log_message <- function(msg) {
  timestamped_msg <- paste0(Sys.time(), " - ", msg)
  print(timestamped_msg)
  cat(timestamped_msg, "\n", file = log_file, append = TRUE)
}

# 2. We download facility records and hourly emissions for each state.
download_state_emissions_data <- function(apiKEY, years, timeOfLastRun, chunk_size = 1,
                                          base_dir = campd_root) {

  apiUrlBase <- "https://api.epa.gov/easey"
  bucketUrlBase <- "https://api.epa.gov/easey/bulk-files/"

  stateCodes <- c("AK", "AL", "AR", "AZ", "CA", "CO", "CT", "DC", "DE", "FL", "GA", "HI",
                  "IA", "ID", "IL", "IN", "KS", "KY", "LA", "MA", "MD", "ME", "MI", "MN",
                  "MO", "MS", "MT", "NC", "ND", "NE", "NH", "NJ", "NM", "NV", "NY", "OH",
                  "OK", "OR", "PA", "PR", "RI", "SC", "SD", "TN", "TX", "UT", "VA", "VT",
                  "WA", "WI", "WV", "WY")

  for (stateCode in stateCodes) {
    log_message(paste("Processing state:", stateCode))

    state_dir <- file.path(base_dir, stateCode)
    yearly_dir <- file.path(state_dir, "Yearly")
    dir.create(state_dir, showWarnings = FALSE, recursive = TRUE)
    dir.create(yearly_dir, showWarnings = FALSE, recursive = TRUE)

    query <- list(year = paste0(years, collapse = '|'),
                  stateCode = stateCode)

    facilitiesUrl <- paste0(apiUrlBase, "/streaming-services/facilities/attributes?API_KEY=", apiKEY)
    res <- GET(facilitiesUrl, query = query)

    if (res$status_code > 399) {
      log_message(paste("Error retrieving facilities data for state:", stateCode))
      log_message(paste("HTTP Status Code:", res$status_code))
      next
    }

    facilitiesData <- fromJSON(rawToChar(res$content), flatten = TRUE)
    if (nrow(facilitiesData) == 0) {
      log_message(paste("No facilities data available for state:", stateCode))
      next
    }

    write_parquet(
      facilitiesData,
      file.path(state_dir, paste0("Facilities_Data_", stateCode, ".parquet"))
    )
    log_message(paste("Facilities data for state", stateCode, "saved successfully."))

    servicesUrl <- paste0(apiUrlBase, "/camd-services/bulk-files?API_KEY=", apiKEY)
    res <- GET(servicesUrl)

    if (res$status_code > 399) {
      log_message(paste("Error retrieving emissions files for state:", stateCode))
      next
    }

    bulkFiles <- fromJSON(rawToChar(res$content))
    bulkFiles$lastUpdated <- strftime(bulkFiles$lastUpdated, "%Y-%m-%dT%H:%M:%S")
    newBulkFiles <- bulkFiles[bulkFiles$lastUpdated > timeOfLastRun, ]
    emissionsFiles <- newBulkFiles[newBulkFiles$metadata$dataType == "Emissions", ]
    hourlyEmissionsFiles <- emissionsFiles[emissionsFiles$metadata$dataSubType == "Hourly", ]
    stateHourlyEmissionsFiles <- hourlyEmissionsFiles[hourlyEmissionsFiles$metadata$stateCode == stateCode, ]

    stateHourlyEmissionsFiles <- stateHourlyEmissionsFiles[stateHourlyEmissionsFiles$metadata$year %in% years, ]

    if (nrow(stateHourlyEmissionsFiles) == 0) {
      log_message(paste("No emissions data available for state:", stateCode))
      next
    }

    # 3. We combine the files for one state and year before writing its Parquet table.
    for (yr in years) {
      log_message(paste("Processing emissions data for state:", stateCode, "year:", yr))

      files_year <- stateHourlyEmissionsFiles[stateHourlyEmissionsFiles$metadata$year == yr, ]

      if (nrow(files_year) == 0) {
        log_message(paste("No emissions data available for state:", stateCode, "year:", yr))
        next
      }

      stateHourlyEmissionsData_chunk <- data.frame()

      for (i in 1:nrow(files_year)) {
        s3Path <- files_year[i, "s3Path"]
        fileUrl <- paste0(bucketUrlBase, s3Path)
        log_message(paste0("Downloading file for state: ", stateCode, ", year: ", yr, " - ", fileUrl))

        # 4. We keep the source extension so the reader can distinguish CSV from Parquet.
        temp_file <- tempfile(fileext = paste0(".", file_ext(s3Path)))

        tryCatch({
          resp <- GET(fileUrl, write_disk(temp_file, overwrite = TRUE), timeout(3600))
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

          stateHourlyEmissionsData_chunk <- rbind(stateHourlyEmissionsData_chunk, tempData)
          gc()

        }, error = function(e) {
          log_message(paste("Error reading file:", fileUrl))
          log_message(e)
        }, finally = {
          unlink(temp_file)
        })
      }

      output_file <- file.path(yearly_dir, paste0("Hourly_Emissions_", stateCode, "_", yr, ".parquet"))
      if (!nrow(stateHourlyEmissionsData_chunk)) {
        log_message(paste("No readable hourly records for", stateCode, yr))
        next
      }
      write_parquet(stateHourlyEmissionsData_chunk, output_file)
      log_message(paste("Emissions data for state", stateCode, "year", yr, "saved successfully."))

      rm(stateHourlyEmissionsData_chunk)
      gc()
    }

    rm(facilitiesData)
    gc()
  }
}

apiKEY <- Sys.getenv("EPA_API_KEY")
if (!nzchar(apiKEY)) stop("Set EPA_API_KEY before downloading CAMPD files")
if (!dir.exists(campd_root)) dir.create(campd_root, recursive = TRUE)
years <- 1995:2024
timeOfLastRun <- strftime("1995-01-01T00:00:00", "%Y-%m-%dT%H:%M:%S")

download_state_emissions_data(apiKEY, years, timeOfLastRun, chunk_size = 1)
