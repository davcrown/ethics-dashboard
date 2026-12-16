# Rules that keep the dashboard from pointing to one person's report. The log is public, but the dashboard shouldn't make
# single cases easy to find, so it shows totals only and has no list or search of cases.

# Counts from 1 up to this are shown as "fewer than 5", and selections smaller than this aren't shown at all
min_count <- 5

# Counted only in campus-wide totals: never by place, time of day, week or outcome, and left out entirely when the
# selection is limited to some location groups
sensitive_charge_groups <- c("Sexual Offenses", "Harassment, Stalking & Hate")

is_small <- function(n) n > 0 & n < min_count

count_label <- function(n) if_else(is_small(n), paste("fewer than", min_count), format(n, big.mark = ",", trim = TRUE))

# Height to draw for a count: small ones all get the same height
shown_height <- function(n) if_else(is_small(n), min_count - 1, as.numeric(n))

# Rows that may be broken down by place, time or outcome; none when there are too few
for_breakdown <- function(df) {
  df <- df %>% filter(!ChargeGroup %in% sensitive_charge_groups)
  if (nrow(df) < min_count) df[0, ] else df
}
