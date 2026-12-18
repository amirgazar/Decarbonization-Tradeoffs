library(arrow)

# 1. We preserve the state folders when converting facility CSV files to Parquet.
input_dir  <- Sys.getenv("PHASED_SIMULATED_DATA_FACILITY_LEVEL", unset="")
if (!nzchar(input_dir) || !dir.exists(input_dir)) stop("Set PHASED_SIMULATED_DATA_FACILITY_LEVEL to a directory of CSV files")
output_dir <- file.path(dirname(input_dir), "Simulated Data parquet")

if (!dir.exists(output_dir)) {
  dir.create(output_dir)
}

csv_paths <- list.files(
  path       = input_dir,
  pattern    = "\\.csv$",
  full.names = TRUE,
  recursive  = TRUE
)

for (csv_path in csv_paths) {
  info <- file.info(csv_path)

  # 2. We skip files smaller than 10 KiB.
  if (is.na(info$size) || info$size < 10 * 1024) {
    message("Skipping (size < 10 KB): ", csv_path)
    next
  }

  rel_path <- substr(csv_path, nchar(input_dir) + 2, nchar(csv_path))
  rel_dir  <- dirname(rel_path)

  # 3. We restrict filenames to letters, digits and underscores.
  raw_name  <- tools::file_path_sans_ext(basename(csv_path))
  safe_name <- gsub("[^A-Za-z0-9_]", "", raw_name)
  if (safe_name == "") safe_name <- "file"

  out_subdir   <- file.path(output_dir, rel_dir)
  if (!dir.exists(out_subdir)) {
    dir.create(out_subdir, recursive = TRUE)
  }
  parquet_path <- file.path(out_subdir, paste0(safe_name, ".parquet"))

  if (file.exists(parquet_path)) {
    message("Already exists: ", parquet_path)
    next
  }

  tbl <- tryCatch(
    arrow::read_csv_arrow(csv_path),
    error = function(e) {
      message("Failed to read CSV: ", rel_path, " (", e$message, ")")
      return(NULL)
    }
  )
  if (is.null(tbl)) next

  written <- tryCatch({
    arrow::write_parquet(tbl, parquet_path)
    TRUE
  }, error = function(e) {
    message("Failed to write Parquet for: ", rel_path, " (", e$message, ")")
    FALSE
  })

  if (!written) next

  message("Converted ", rel_path, " to ", parquet_path)
}

message("Parquet output directory is ", output_dir)

sanitize <- function(x) {
  y <- gsub("[^A-Za-z0-9_]", "", x)
  if (y == "") stop("Filename became empty after sanitizing: ‘", x, "’")
  y
}

parquet_root <- Sys.getenv("PHASED_SIMULATED_DATA_PARQUET", unset=output_dir)

all_parquets <- list.files(
  path       = parquet_root,
  pattern    = "\\.parquet$",
  full.names = TRUE,
  recursive  = TRUE
)

for (old_path in all_parquets) {
  # 4. We derive the state prefix from the first folder below the Parquet root.
  rel_path <- substring(old_path, nchar(parquet_root) + 2)
  parts    <- strsplit(rel_path, .Platform$file.sep)[[1]]
  state    <- parts[1]

  fname <- basename(old_path)
  if (grepl(paste0("^", state, "_"), fname)) next

  base     <- tools::file_path_sans_ext(fname)
  safe     <- sanitize(base)
  new_name <- paste0(state, "_", safe, ".parquet")
  new_path <- file.path(dirname(old_path), new_name)

  if (file.exists(new_path)) {
    warning("Skipping existing destination ", new_name)
    next
  }

  if (file.rename(old_path, new_path)) {
    message("Renamed: ", fname, " → ", new_name)
  } else {
    warning("Failed to rename: ", fname)
  }
}

message("Finished adding state prefixes.")
