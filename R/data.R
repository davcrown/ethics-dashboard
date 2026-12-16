# Loads the CSVs in data/ (written by update_data.py) and prepares them for the dashboard.

# Everything the UI and server need
load_dashboard <- function(folder = "data") {
  crime <- load_crime_data(folder)
  coords <- read_csv(file.path(folder, "location_coords.csv"), col_types = "cddc")
  report_new_names(crime, coords)
  c(list(crime = crime, coords = coords, wayback = load_wayback(file.path(folder, "wayback_snapshots.csv"))),
    load_coverage(file.path(folder, "coverage_log.csv"), crime))
}

# One row per charge, from every crimelog_*.csv (one file per semester)
load_crime_data <- function(folder) {
  files <- list.files(folder, pattern = "^crimelog_.*\\.csv$", full.names = TRUE)
  bind_rows(lapply(files, read_csv, col_types = cols(.default = "c"), na = "")) %>%
    distinct(CaseNumber, Nature_Split, TimeReported, .keep_all = TRUE) %>%
    # Some archived copies double-escaped "&"; a few old rows have no location
    mutate(across(c(Nature, Nature_Split, Location, Disposition), ~ str_replace_all(.x, "&amp;", "&")),
           Location = coalesce(Location, "Unknown Location"),
           Location = coalesce(unname(location_aliases[Location]), Location)) %>%
    clean_dispositions() %>%
    add_derived_columns() %>%
    mark_split_reports()
}

# RUPD sometimes files one report as several lettered cases (123456A to K). Those share a number, report time,
# place and charge. SplitRepeat marks every case after the first, so the dashboard can count such a report once.
mark_split_reports <- function(crime_data) {
  crime_data %>%
    mutate(ReportNumber = str_remove(CaseNumber, "(?<=\\d)[A-Za-z]+$")) %>%
    group_by(ReportNumber, TimeReported, Location, Nature_Split) %>%
    mutate(SplitCases = n_distinct(CaseNumber), SplitRepeat = CaseNumber != min(CaseNumber)) %>%
    ungroup()
}

# See disposition_terms in lookups.R
clean_dispositions <- function(crime_data) {
  # Longest terms first so "Open/Active" isn't read as "Active", "Cleared by Arrest" as "Cleared", etc.
  terms_by_length <- names(disposition_terms)[order(-nchar(names(disposition_terms)))]
  disposition_pattern <- paste0("(", paste(str_replace_all(terms_by_length, "([/()-])", "\\\\\\1"), collapse = "|"), ")")

  crime_data %>%
    mutate(Outcomes = lapply(str_extract_all(coalesce(Disposition, ""), disposition_pattern),
                             function(x) unname(disposition_terms[x]))) %>%
    group_by(CaseNumber, TimeReported) %>%
    mutate(ChargeIndex = row_number(), ChargesInCase = n()) %>%
    ungroup() %>%
    mutate(
      DispositionClean = mapply(function(outcomes, i, n) {
        if (length(outcomes) == 0) return(NA_character_)
        if (length(outcomes) == n) return(outcomes[i])
        outcomes[which.min(match(outcomes, disposition_terms))]
      }, Outcomes, ChargeIndex, ChargesInCase),
      OutcomeGroup = factor(group_of(DispositionClean, outcome_groups, "Not Listed"), levels = names(outcome_groups))
    ) %>%
    select(-Outcomes, -ChargeIndex, -ChargesInCase)
}

add_derived_columns <- function(crime_data) {
  crime_data %>%
    mutate(
      ChargeGroup = factor(group_of(Nature_Split, charge_groups, "Other"), levels = names(charge_groups)),
      LocationGroup = if_else(str_detect(Location, "^(Entrance|Gate)"), "Campus Grounds & Roads",
                              group_of(Location, location_groups, "Unknown Location")),
      LocationGroup = factor(LocationGroup, levels = names(location_groups)),
      HourReported = unname(sapply(TimeReported, parse_hour_fixed)),
      OccStart = parse_log_datetime(TimeOccurredStart),
      OccEnd = parse_log_datetime(TimeOccurredEnd),
      # Only trust the occurred time when RUPD narrowed it to a window of 2 hours or less;
      # wide windows (e.g. "midnight" to "11:59 p.m.") mean the real time is unknown
      OccWindowHrs = as.numeric(difftime(OccEnd, OccStart, units = "hours")),
      HourOccurred = if_else(!is.na(OccWindowHrs) & OccWindowHrs >= 0 & OccWindowHrs <= 2,
                             hour(OccStart), NA_integer_),
      Date = mdy(str_sub(TimeReported, 1, 10)),
      Semester = semester_of(Date)
    )
}

# Names in the data that should be added to lookups.R or location_coords.csv
report_new_names <- function(crime_data, location_coords) {
  all_locations <- unique(crime_data$Location)
  ungrouped_charges <- setdiff(unique(crime_data$Nature_Split), unlist(charge_groups))
  ungrouped_locations <- setdiff(all_locations, c(unlist(location_groups), grep("^(Entrance|Gate)", all_locations, value = TRUE)))
  unmapped <- setdiff(all_locations, c(location_coords$Location, location_groups[["Off Campus"]], location_groups[["Unknown Location"]]))
  if (length(ungrouped_charges) > 0) message("Charges not in charge_groups (shown as Other): ", paste(ungrouped_charges, collapse = ", "))
  if (length(ungrouped_locations) > 0) message("Locations not in location_groups (shown as Unknown Location): ", paste(ungrouped_locations, collapse = ", "))
  if (length(unmapped) > 0) message("Locations without map coordinates (left off the map): ", paste(unmapped, collapse = ", "))
}

# Which days the collected data actually covers. coverage_log.csv lists the date range of every scrape; the
# log only shows ~60 days at a time, so older semesters recovered from archived copies have gaps.
load_coverage <- function(file, crime_data) {
  coverage_log <- if (file.exists(file)) {
    read_csv(file, col_types = cols(Source = "c", Start = "D", End = "D"))
  } else {
    crime_data %>% group_by(Semester) %>% summarise(Start = min(Date), End = max(Date))
  }

  covered_days <- coverage_log %>%
    rowwise() %>%
    reframe(Day = seq(Start, End, by = "day")) %>%
    distinct(Day)

  all_days <- tibble(Day = seq(floor_date(min(covered_days$Day), "year"),
                               ceiling_date(max(covered_days$Day), "year") - 1, by = "day"))
  coverage <- all_days %>%
    # Days after the last scrape haven't happened yet (or aren't collected yet), so they don't count against coverage
    filter(Day <= max(covered_days$Day)) %>%
    mutate(Semester = semester_of(Day), Covered = Day %in% covered_days$Day) %>%
    group_by(Semester) %>%
    filter(any(Covered)) %>%
    summarise(Start = min(Day[Covered]), End = max(Day[Covered]),
              DaysCovered = sum(Covered), PctCovered = mean(Covered)) %>%
    filter(Semester %in% crime_data$Semester) %>%
    arrange(desc(Start))

  list(coverage = coverage, covered_days = covered_days, all_days = all_days)
}

# Archived copies of the log used for backfill
load_wayback <- function(file) {
  if (file.exists(file)) {
    read_csv(file, col_types = cols(Snapshot = "c", SavedOn = "D", CoversFrom = "D",
                                      CoversTo = "D", ArchiveURL = "c"))
  } else {
    tibble(Snapshot = character(), SavedOn = as.Date(character()), CoversFrom = as.Date(character()),
           CoversTo = as.Date(character()), ArchiveURL = character())
  }
}

# HELPERS ---------------------------------------------------------------------------------------

semester_of <- function(d) {
  m <- month(d)
  paste(case_when(m <= 5 ~ "Spring", m <= 7 ~ "Summer", TRUE ~ "Fall"), year(d))
}

# The group each value belongs to, or `other` when it isn't listed
group_of <- function(x, groups, other) {
  lookup <- setNames(rep(names(groups), lengths(groups)), unlist(groups))
  coalesce(unname(lookup[x]), other)
}

# "8:45 p.m.", "midnight", "noon" -> hour 0-23 (NA when the time can't be read)
parse_hour_fixed <- function(time_str) {
  if (is.na(time_str)) return(NA)
  ts <- tolower(trimws(time_str))
  if (grepl("midnight", ts)) return(0)
  if (grepl("noon", ts)) return(12)
  h_match <- str_extract(ts, "\\d+(?=:)")
  if (is.na(h_match)) h_match <- str_extract(ts, "\\d+(?=\\s*(a|p))")
  p_match <- str_extract(ts, "(a\\.m\\.|p\\.m\\.|am|pm)")
  if (is.na(h_match) || is.na(p_match)) return(NA)
  hr <- as.numeric(h_match)
  if (grepl("p", p_match) && hr != 12) hr <- hr + 12
  if (grepl("a", p_match) && hr == 12) hr <- 0
  return(hr)
}

# "10/16/2026 8:45 p.m." -> date-time (NA when the time can't be read)
parse_log_datetime <- function(x) {
  hr <- unname(sapply(x, parse_hour_fixed))
  mins <- as.numeric(str_match(x, ":(\\d{2})")[, 2])
  mins[is.na(mins)] <- 0
  suppressWarnings(mdy(str_sub(x, 1, 10))) + hours(hr) + minutes(mins)
}

# "8 a.m." style labels for an hour 0-23 (wraps past midnight)
hour_label <- function(h) {
  h <- h %% 24
  paste(ifelse(h %% 12 == 0, 12, h %% 12), ifelse(h < 12, "a.m.", "p.m."))
}
