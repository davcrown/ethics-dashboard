# Messages shown above the tabs

# Why a selection shows nothing. n is the number of charges that match.
empty_reason <- function(n, locations, groups, period) {
  if (length(locations) == 0) return("No location groups are ticked.")
  if (length(groups) == 0) return("No charge groups are ticked.")
  if (all(groups %in% sensitive_charge_groups) && length(locations) < length(location_groups)) {
    return("To protect people's privacy, these charges are only counted for the whole campus. Tick every location group to see them.")
  }
  if (n > 0) {
    return(paste0("Fewer than ", min_count, " charges in ", period,
                  " match these filters. To protect people's privacy, selections this small aren't shown."))
  }
  paste0("Nothing in ", period, " matches these filters.")
}

# Explains split reports (see mark_split_reports in data.R), with a link to count them once. Names no place, date or
# case. Takes the rows before repeats are dropped; NULL when there are hardly any. marked: this tab's charts use asterisks.
split_notice <- function(df, counted_once, marked) {
  if (sum(df$SplitRepeat) < split_threshold) return(NULL)
  if (counted_once) {
    return(div(class = "notice", strong("Split reports are counted once. "),
               "This leaves out repeat charges that RUPD lists under extra cases. Some may be separate incidents reported together. ",
               actionLink("toggleSplits", "Count every case, as in the log")))
  }
  div(class = "notice", strong("Some counts include split reports. "),
      "RUPD sometimes files one report as several cases. These can make a place, hour or week look busier than it was. ",
      if (marked) "An asterisk (*) marks the bars most affected. ",
      actionLink("toggleSplits", "Count each split report once"))
}
