# The headline numbers on the Overview tab

stat_card <- function(label, value, detail) {
  div(class = "stat-card", div(class = "stat-label", label), div(class = "stat-value", value), div(class = "stat-detail", detail))
}

# A card naming the most common value, unless even that one has a small count
top_value_card <- function(label, x) {
  counts <- sort(table(as.character(x)), decreasing = TRUE)
  if (length(counts) == 0 || counts[[1]] < min_count) return(stat_card(label, "None stands out", "Every count is below 5"))
  stat_card(label, names(counts)[1], paste(count_label(counts[[1]]), "charges"))
}

# Compares cases per covered week with the same season a year earlier, since spring, summer and fall differ a lot.
# No percentage when either side is too small for one to mean much. When split reports (see mark_split_reports in data.R)
# change the answer, the card also gives the figure that counts each one once.
year_change_card <- function(df, semester, coverage) {
  before <- paste(word(semester, 1), as.integer(word(semester, 2)) - 1)
  label <- paste("Compared with", before)
  rate <- function(s, rows = df) {
    row <- coverage[coverage$Semester == s, ]
    cases <- n_distinct(rows$CaseNumber[rows$Semester == s])
    list(cases = cases, per_week = cases / (row$DaysCovered / 7), covered = row$PctCovered)
  }
  if (!before %in% coverage$Semester) return(stat_card(label, "No data", paste("The log for", before, "was not saved.")))

  now <- rate(semester)
  then <- rate(before)
  weekly <- paste0(sprintf("%.1f", now$per_week), " cases a week, was ", sprintf("%.1f", then$per_week))
  if (min(now$cases, then$cases) < 10) return(stat_card(label, "Too few to compare", "Fewer than 10 cases in one of them"))
  change_text <- function(now, then) {
    change <- round(100 * (now$per_week / then$per_week - 1))
    if (change == 0) "About the same" else sprintf("%+d%%", as.integer(change))
  }
  change <- change_text(now, then)
  once <- df %>% filter(!SplitRepeat)
  change_once <- change_text(rate(semester, once), rate(before, once))
  splits <- if (change_once != change) paste0(". Counting split reports once: ", str_to_lower(change_once)) else ""
  caution <- if (min(now$covered, then$covered) < 0.5) " (less than half the days covered, so read with caution)" else ""
  stat_card(label, change, paste0(weekly, caution, splits))
}

# df: the current selection; all_semesters: the same filters across every semester
overview_cards <- function(df, all_semesters, semester, coverage) {
  single <- semester != "All Semesters"
  div(class = "stat-grid",
      stat_card("Cases reported", count_label(n_distinct(df$CaseNumber)), paste(count_label(nrow(df)), "charges")),
      if (single) year_change_card(all_semesters, semester, coverage),
      top_value_card("Most common charge", df$ChargeGroup),
      top_value_card("Most charges at", for_breakdown(df)$LocationGroup),
      if (single) {
        stat_card("Days with data", paste0(round(100 * coverage$PctCovered[coverage$Semester == semester]), "%"), paste0("of ", semester, if (semester == coverage$Semester[1]) " so far"))
      } else {
        stat_card("Semesters with data", nrow(coverage), paste(min(year(coverage$Start)), "to", max(year(coverage$End))))
      })
}
