# Written by Codex

# Packages ----
library(arrow)
library(dataverse)
library(tidyverse)

# Configuration ----
dataverse_server <- "dataverse.harvard.edu"
dataset_doi <- "10.7910/DVN/II2DB6"
dataset_version <- "11.0"
source_filename <- "cumulative_2006-2024.feather"
expected_md5 <- "95af5719808e036f215732cb6f26bf2f"
output_directory <- Sys.getenv(
  "SPLIT_TICKET_DATA_DIR",
  unset = "data"
)
output_file <- file.path(output_directory, source_filename)

required_columns <- c(
  "year",
  "cd_up",
  "voted_pres_party",
  "voted_rep_party"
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
validate_cces_file <- function(path) {
  actual_md5 <- unname(tools::md5sum(path))

  if (!identical(actual_md5, expected_md5)) {
    stop(glue::glue(
      "{path} does not match CCES cumulative version {dataset_version}. ",
      "Expected MD5 {expected_md5}; found {actual_md5}. Move the existing ",
      "file aside before rerunning this script."
    ))
  }

  validation_data <- read_feather(
    path,
    col_select = all_of(required_columns)
  )
  missing_columns <- setdiff(required_columns, names(validation_data))

  if (length(missing_columns) > 0) {
    stop(glue::glue(
      "The downloaded CCES file is missing: ",
      "{str_c(missing_columns, collapse = ', ')}."
    ))
  }

  observed_years <- validation_data |>
    distinct(year) |>
    arrange(year) |>
    pull(year)

  if (!all(2006:2024 %in% observed_years)) {
    stop("The downloaded CCES file does not contain every year from 2006–2024.")
  }

  invisible(path)
}

# Download ----
download_cces_file <- function() {
  temporary_file <- tempfile(
    pattern = "cumulative_2006-2024_",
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
    "Downloading {source_filename} from {dataset_doi}, ",
    "version {dataset_version}."
  ))
  source_file_id <- resolve_source_file_id()
  source_url <- glue::glue(
    "https://{dataverse_server}/api/access/datafile/{source_file_id}"
  )

  # dataverse::get_file() searches only the current file index when given a
  # numeric ID. Resolve the historical version with dataverse::get_dataset(),
  # then stream that exact public file ID rather than loading 141 MB into RAM.
  download.file(
    url = source_url,
    destfile = temporary_file,
    mode = "wb",
    quiet = FALSE
  )

  validate_cces_file(temporary_file)
  fs::file_move(temporary_file, output_file)
  message(glue::glue("Saved {output_file}."))
}

# Output ----
fs::dir_create(output_directory)

if (fs::file_exists(output_file)) {
  validate_cces_file(output_file)
  message(glue::glue(
    "Using existing verified file {output_file}."
  ))
} else {
  download_cces_file()
}
