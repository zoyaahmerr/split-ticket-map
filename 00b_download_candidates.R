# Written by Codex

# Packages ----
library(dataverse)
library(haven)
library(tidyverse)

# Configuration ----
dataverse_server <- "dataverse.harvard.edu"
dataset_doi <- "10.7910/DVN/DGDRDT"
dataset_version <- "4.1"
source_filename <- "candidates_2006-2024.tab"
output_filename <- "candidates_2006-2024.dta"
expected_md5 <- "3d90f2105c79b9542a2ae6932ca8aa24"
output_directory <- Sys.getenv(
  "SPLIT_TICKET_DATA_DIR",
  unset = "data"
)
output_file <- file.path(output_directory, output_filename)

required_columns <- c(
  "year",
  "state",
  "office",
  "dist",
  "type",
  "party",
  "name_snyder",
  "inc"
)

# Dataverse metadata ----
resolve_source_file_id <- function() {
  versioned_dataset <- get_dataset(
    dataset = dataset_doi,
    version = dataset_version,
    server = dataverse_server
  )
  matching_rows <- which(
    versioned_dataset$files[["label"]] == source_filename
  )

  if (length(matching_rows) != 1) {
    stop(glue::glue(
      "Expected one {source_filename} file in {dataset_doi} ",
      "version {dataset_version}; found {length(matching_rows)}."
    ))
  }

  versioned_dataset$files[["id"]][[matching_rows]]
}

# Validation ----
validate_candidate_file <- function(path) {
  actual_md5 <- unname(tools::md5sum(path))

  if (!identical(actual_md5, expected_md5)) {
    stop(glue::glue(
      "{path} does not match CAGE version {dataset_version}. ",
      "Expected MD5 {expected_md5}; found {actual_md5}. Move the existing ",
      "file aside before rerunning this script."
    ))
  }

  candidate_data <- read_dta(path)
  missing_columns <- setdiff(required_columns, names(candidate_data))

  if (length(missing_columns) > 0) {
    stop(glue::glue(
      "The downloaded candidate file is missing: ",
      "{str_c(missing_columns, collapse = ', ')}."
    ))
  }

  observed_years <- candidate_data |>
    distinct(year) |>
    arrange(year) |>
    pull(year)

  if (!all(2006:2024 %in% observed_years)) {
    stop(
      "The downloaded candidate file does not contain every year from 2006–2024."
    )
  }

  invisible(path)
}

# Download ----
download_candidate_file <- function() {
  temporary_file <- tempfile(
    pattern = "candidates_2006-2024_",
    tmpdir = output_directory,
    fileext = ".download"
  )
  on.exit(
    if (fs::file_exists(temporary_file)) {
      fs::file_delete(temporary_file)
    },
    add = TRUE
  )

  message(glue::glue(
    "Downloading the original {output_filename} from {dataset_doi}, ",
    "version {dataset_version}."
  ))
  source_file_id <- resolve_source_file_id()
  file_bytes <- get_file(
    file = source_file_id,
    format = "original",
    server = dataverse_server,
    original = TRUE,
    progress = interactive()
  )
  writeBin(file_bytes, temporary_file)
  rm(file_bytes)

  validate_candidate_file(temporary_file)
  fs::file_move(temporary_file, output_file)
  message(glue::glue("Saved {output_file}."))
}

# Output ----
fs::dir_create(output_directory)

if (fs::file_exists(output_file)) {
  validate_candidate_file(output_file)
  message(glue::glue(
    "Using existing verified file {output_file}."
  ))
} else {
  download_candidate_file()
}
