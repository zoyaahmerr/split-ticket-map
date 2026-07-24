# Written by Codex

# Packages ----
library(haven)
library(jsonlite)
library(tidyverse)

# Dependency checks ----
minimum_cces_mrp_prep_version <- package_version("0.1.14")
installed_cces_mrp_prep_version <- packageVersion("ccesMRPprep")

if (installed_cces_mrp_prep_version < minimum_cces_mrp_prep_version) {
  stop(glue::glue(
    "ccesMRPprep >= {minimum_cces_mrp_prep_version} is required ",
    "because that release added 2024 presidential-election data."
  ))
}

# Configuration ----
presidential_years <- c(2008, 2012, 2016, 2020, 2024)

election_dates <- tribble(
  ~year, ~election_date,
  2008, "2008-11-04",
  2012, "2012-11-06",
  2016, "2016-11-08",
  2020, "2020-11-03",
  2024, "2024-11-05"
) |>
  mutate(election_date = as.Date(election_date))

legislator_urls <- c(
  current = glue::glue(
    "https://unitedstates.github.io/congress-legislators/",
    "legislators-current.json"
  ),
  historical = glue::glue(
    "https://unitedstates.github.io/congress-legislators/",
    "legislators-historical.json"
  )
)

# Helpers ----
first_or_missing <- function(value) {
  if (is.null(value) || length(value) == 0) {
    return(NA_character_)
  }

  as.character(value[[1]])
}

name_tokens <- function(name) {
  normalized_name <- name |>
    replace_na("") |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_upper() |>
    str_replace_all("[^A-Z0-9]+", " ") |>
    str_squish()

  raw_tokens <- str_split(normalized_name, "\\s+")[[1]]
  tokens <- raw_tokens[raw_tokens != ""]
  initial_tokens <- tokens[str_length(tokens) == 1]

  unique(c(
    tokens,
    if (length(initial_tokens) >= 2) {
      str_c(initial_tokens, collapse = "")
    }
  ))
}

candidate_matches_member <- function(
  candidate_name,
  member_first,
  member_middle,
  member_last,
  member_nickname
) {
  candidate_name_tokens <- name_tokens(candidate_name)
  member_last_tokens <- name_tokens(member_last) |>
    setdiff(c("JR", "SR", "II", "III", "IV"))
  member_given_tokens <- name_tokens(str_c(
    replace_na(member_first, ""),
    replace_na(member_middle, ""),
    replace_na(member_nickname, ""),
    sep = " "
  )) |>
    setdiff(c("JR", "SR", "II", "III", "IV"))

  last_name_matches <- length(member_last_tokens) > 0 &&
    all(member_last_tokens %in% candidate_name_tokens)

  exact_given_name_matches <- any(
    member_given_tokens %in% candidate_name_tokens
  )
  candidate_prefixes <- candidate_name_tokens |>
    keep(\(token) str_length(token) >= 3) |>
    str_sub(1, 3)
  member_prefixes <- member_given_tokens |>
    keep(\(token) str_length(token) >= 3) |>
    str_sub(1, 3)
  prefix_given_name_matches <- any(member_prefixes %in% candidate_prefixes)

  last_name_matches &&
    (exact_given_name_matches || prefix_given_name_matches)
}

read_legislator_terms <- function(url) {
  source_file <- tempfile(fileext = ".json")
  download.file(url, source_file, mode = "wb", quiet = TRUE)
  legislators <- read_json(source_file, simplifyVector = FALSE)

  map_dfr(legislators, \(legislator) {
    map_dfr(legislator$terms, \(term) {
      tibble(
        bioguide_id = first_or_missing(legislator$id$bioguide),
        member_first = first_or_missing(legislator$name$first),
        member_middle = first_or_missing(legislator$name$middle),
        member_last = first_or_missing(legislator$name$last),
        member_nickname = first_or_missing(legislator$name$nickname),
        term_type = first_or_missing(term$type),
        term_start = as.Date(first_or_missing(term$start)),
        term_end = as.Date(first_or_missing(term$end)),
        state = first_or_missing(term$state),
        district = suppressWarnings(
          as.integer(first_or_missing(term$district))
        ),
        source_party = first_or_missing(term$party)
      )
    })
  })
}

build_presidential_vote <- function(year) {
  object_name <- glue::glue("cd_info_{year}")
  data(
    list = object_name,
    package = "ccesMRPprep",
    envir = environment()
  )
  district_data <- get(object_name, envir = environment())
  republican_share_column <- case_when(
    year == 2008 ~ "pct_mccain",
    year == 2012 ~ "pct_romney",
    year %in% c(2016, 2020, 2024) ~ "pct_trump"
  )

  district_data |>
    transmute(
      year = as.integer(year),
      cd = as.character(cd),
      rep_pres_two_party_share = .data[[republican_share_column]],
      dem_pres_two_party_share = 1 - rep_pres_two_party_share
    )
}

# Exact House service histories ----
legislator_terms_raw <- legislator_urls |>
  map_dfr(read_legislator_terms, .id = "source_file")

house_terms <- legislator_terms_raw |>
  filter(
    term_type == "rep",
    !is.na(bioguide_id),
    !is.na(term_start),
    !is.na(term_end)
  ) |>
  mutate(
    party = case_when(
      source_party == "Democrat" ~ "D",
      source_party == "Republican" ~ "R",
      TRUE ~ NA_character_
    )
  ) |>
  distinct(
    bioguide_id,
    term_start,
    term_end,
    state,
    district,
    source_party,
    .keep_all = TRUE
  )

member_first_terms <- house_terms |>
  group_by(bioguide_id) |>
  summarize(
    first_house_start = min(term_start),
    first_elected_year = if_else(
      lubridate::month(first_house_start) == 1 &&
        lubridate::mday(first_house_start) <= 7,
      lubridate::year(first_house_start) - 1L,
      lubridate::year(first_house_start)
    ),
    .groups = "drop"
  )

active_house_members_base <- election_dates |>
  crossing(house_terms) |>
  filter(
    term_start < election_date,
    term_end > election_date,
    party %in% c("D", "R")
  ) |>
  select(
    year,
    election_date,
    bioguide_id,
    member_first,
    member_middle,
    member_last,
    member_nickname,
    state,
    district,
    party
  ) |>
  distinct()

active_member_service <- active_house_members_base |>
  select(year, election_date, bioguide_id) |>
  inner_join(
    house_terms,
    by = "bioguide_id",
    relationship = "many-to-many"
  ) |>
  filter(term_start < election_date) |>
  mutate(
    service_end = pmin(term_end, election_date),
    service_days = pmax(
      as.numeric(service_end - term_start),
      0
    )
  ) |>
  group_by(year, bioguide_id) |>
  summarize(
    house_service_years = sum(service_days) / 365.25,
    house_terms_started = n_distinct(term_start),
    .groups = "drop"
  )

active_house_members <- active_house_members_base |>
  left_join(
    active_member_service,
    by = c("year", "bioguide_id"),
    relationship = "one-to-one"
  ) |>
  left_join(
    member_first_terms,
    by = "bioguide_id",
    relationship = "many-to-one"
  )

duplicate_active_members <- active_house_members |>
  count(year, bioguide_id) |>
  filter(n > 1)

if (nrow(duplicate_active_members) > 0) {
  stop("A member has more than one active House term on an election date.")
}

# Match incumbents to general-election candidates ----
candidate_data_raw <- read_dta("data/candidates_2006-2024.dta")

candidate_rows <- candidate_data_raw |>
  filter(
    office == "H",
    type == "G",
    year %in% presidential_years,
    party %in% c("D", "R")
  ) |>
  transmute(
    year = as.integer(year),
    state = as.character(state),
    dist = as.integer(dist),
    party = as.character(party),
    name_snyder = as.character(name_snyder),
    source_incumbent = as.integer(inc >= 1)
  ) |>
  distinct()

candidate_match_pool <- candidate_rows |>
  inner_join(
    active_house_members,
    by = c("year", "state", "party"),
    relationship = "many-to-many"
  ) |>
  mutate(
    name_matches = pmap_lgl(
      list(
        name_snyder,
        member_first,
        member_middle,
        member_last,
        member_nickname
      ),
      candidate_matches_member
    ),
    audited_exception = (
      year == 2008 &
        state == "CA" &
        dist == 52 &
        party == "R" &
        str_detect(name_snyder, "HUNTER")
    ) | (
      year == 2008 &
        state == "IL" &
        dist == 19 &
        party == "D" &
        name_snyder == "DAVIS, DANIEL"
    )
  ) |>
  filter(name_matches, !audited_exception)

candidate_match_counts <- candidate_match_pool |>
  count(year, state, dist, party, name_snyder) |>
  filter(n > 1)

if (nrow(candidate_match_counts) > 0) {
  print(candidate_match_counts)
  stop("At least one candidate matched more than one active House member.")
}

candidate_matches <- candidate_match_pool |>
  select(
    year,
    state,
    dist,
    party,
    name_snyder,
    bioguide_id,
    first_house_start,
    first_elected_year,
    house_service_years,
    house_terms_started
  )

house_candidate_tenure <- candidate_rows |>
  left_join(
    candidate_matches,
    by = c("year", "state", "dist", "party", "name_snyder"),
    relationship = "one-to-one"
  ) |>
  mutate(
    current_incumbent = as.integer(!is.na(bioguide_id)),
    house_service_years = replace_na(house_service_years, 0),
    house_terms_started = replace_na(house_terms_started, 0L)
  )

incumbency_disagreements <- house_candidate_tenure |>
  filter(current_incumbent != source_incumbent) |>
  select(
    year,
    state,
    dist,
    party,
    name_snyder,
    source_incumbent,
    current_incumbent,
    first_elected_year,
    house_service_years
  )

message("Candidate-source incumbency disagreements:")
print(incumbency_disagreements, n = Inf)

# Congressional-district presidential vote ----
cd_presidential_vote <- presidential_years |>
  map_dfr(build_presidential_vote)

duplicate_cd_votes <- cd_presidential_vote |>
  count(year, cd) |>
  filter(n > 1)

if (nrow(duplicate_cd_votes) > 0) {
  stop("Congressional-district presidential vote rows are not unique.")
}

if (
  anyNA(cd_presidential_vote$rep_pres_two_party_share) ||
    anyNA(cd_presidential_vote$dem_pres_two_party_share)
) {
  stop("Congressional-district presidential vote shares contain missing values.")
}

# Output ----
dir.create("data", showWarnings = FALSE)

house_member_tenure <- active_house_members |>
  mutate(
    election_date = as.character(election_date),
    first_house_start = as.character(first_house_start)
  )

house_candidate_tenure_output <- house_candidate_tenure |>
  mutate(first_house_start = as.character(first_house_start))

write_dta(
  house_member_tenure,
  "data/house_member_tenure.dta",
  version = 14
)
write_dta(
  house_candidate_tenure_output,
  "data/house_candidate_tenure.dta",
  version = 14
)
write_dta(
  cd_presidential_vote,
  "data/cd_presidential_vote.dta",
  version = 14
)
