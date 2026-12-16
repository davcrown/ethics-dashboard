# Charts. Each function takes the rows to show and returns a plotly chart (NULL when there is nothing to draw).
#
# Small counts are replaced (see privacy.R) before anything is handed to ggplot, because everything in a chart is sent
# to the visitor's browser, including what isn't visible.

semester_colors <- c("#00205B", "#A8860B", "#7C7E7F", "#5E84C0")
season_colors <- c("Spring" = "#A8860B", "Summer" = "#7C7E7F", "Fall" = "#00205B")
small_color <- "#94A0B4"
small_key <- "Fewer than 5 (exact number hidden)"

# All charts: hide the plotly toolbar, put any legend on top, and turn off drag-to-zoom, which traps scrolling on
# phones. Titles are page headings (see chart_output in ui.R), because plotly cuts long ones off on small screens.
to_plotly <- function(p, ...) {
  ggplotly(p, ...) %>%
    layout(dragmode = FALSE, xaxis = list(fixedrange = TRUE), yaxis = list(fixedrange = TRUE),
           legend = list(orientation = "h", x = 0, y = 1.02, yanchor = "bottom", title = list(text = "")),
           margin = list(t = 30)) %>%
    config(displayModeBar = FALSE)
}

# Shortens axis labels on phones; tooltips keep the full name
fit_label <- function(x, narrow) if (narrow) str_trunc(x, 22) else x

# Text version of a chart for screen readers, built from its tooltips
chart_text <- function(p) {
  if (is.null(p)) return("")
  tips <- unlist(lapply(p$x$data, function(trace) if (!identical(trace$mode, "text")) as.character(trace$text)))
  tips <- unique(tips[!is.na(tips) & nzchar(tips) & !str_detect(tips, ": 0( |$)")])
  paste0(paste(tips, collapse = "; "), ".")
}

# Marks a bar with an asterisk when split reports (see mark_split_reports) add this many charges to it
split_threshold <- 3
is_split <- function(n, repeats) !is_small(n) & repeats >= split_threshold
split_mark <- function(n, repeats) if_else(is_split(n, repeats), " *", "")
split_tip <- function(n, repeats) if_else(is_split(n, repeats), " (includes repeat cases from split reports)", "")

# Horizontal bar chart, largest at top. Small counts all get the same pale bar and are ordered by name, so neither
# their length nor their order gives the number away.
ranked_bars <- function(values, repeats, fill, narrow = FALSE) {
  if (length(values) == 0) return(NULL)
  bar_data <- tibble(Label = as.character(values), Repeat = repeats) %>%
    group_by(Label) %>%
    summarise(n = n(), Repeats = sum(Repeat)) %>%
    mutate(Shown = shown_height(n), Key = if_else(is_small(n), small_key, "Number of charges"),
           Axis = paste0(fit_label(Label, narrow), split_mark(n, Repeats)),
           Tip = paste0(Label, ": ", count_label(n), split_tip(n, Repeats))) %>%
    arrange(Key == "Number of charges", Shown, desc(Label)) %>%
    select(Label, Shown, Key, Axis, Tip)
  axis_labels <- setNames(bar_data$Axis, bar_data$Label)
  bar_data$Label <- factor(bar_data$Label, levels = bar_data$Label)

  p <- ggplot(bar_data, aes(x = Label, y = Shown, fill = Key, text = Tip)) +
    geom_col() + scale_x_discrete(labels = axis_labels) + coord_flip() +
    scale_fill_manual(values = setNames(c(fill, small_color), c("Number of charges", small_key))) +
    theme_minimal(base_size = 13) +
    theme(legend.position = if (any(bar_data$Key == small_key)) "top" else "none") +
    labs(x = "", y = "Charges", fill = "")
  to_plotly(p, tooltip = "text")
}

# Grid of location groups against charge groups, limited to the selected ones
cross_chart <- function(df, locations, charges) {
  if (nrow(df) == 0) return(NULL)
  cross <- df %>%
    count(LocationGroup, ChargeGroup, .drop = FALSE) %>%
    filter(LocationGroup %in% locations, ChargeGroup %in% setdiff(charges, sensitive_charge_groups)) %>%
    transmute(ChargeGroup, LocationGroup = factor(LocationGroup, levels = rev(levels(LocationGroup))),
              Shown = shown_height(n),
              Cell = case_when(n == 0 ~ "", is_small(n) ~ "<5", TRUE ~ as.character(n)),
              Tip = paste0(LocationGroup, " - ", ChargeGroup, ": ", count_label(n)))

  p <- ggplot(cross, aes(x = ChargeGroup, y = LocationGroup, fill = Shown, text = Tip)) +
    geom_tile(color = "white") +
    geom_text(aes(label = Cell), size = 3, color = if_else(cross$Shown > max(cross$Shown) / 2, "white", "#00205B")) +
    scale_fill_gradient(low = "#F2F4F8", high = "#00205B") +
    theme_minimal(base_size = 13) +
    theme(axis.text.x = element_text(angle = 35, hjust = 1), legend.position = "none", panel.grid = element_blank()) +
    labs(x = "", y = "")
  to_plotly(p, tooltip = "text")
}

# NULL when no record has a usable time
hourly_chart <- function(hours, repeats, narrow = FALSE) {
  if (length(hours) < min_count) return(NULL)
  hourly_data <- tibble(Hour = hours, Repeat = repeats) %>%
    group_by(Hour) %>%
    summarise(n = n(), Repeats = sum(Repeat)) %>%
    complete(Hour = 0:23, fill = list(n = 0, Repeats = 0)) %>%
    transmute(Hour, Shown = shown_height(n), Key = if_else(is_small(n), small_key, "Number of charges"),
              Mark = split_mark(n, Repeats),
              Tip = paste0(hour_label(Hour), " to ", hour_label(Hour + 1), ": ", count_label(n), split_tip(n, Repeats)))

  ticks <- seq(0, 21, if (narrow) 6 else 3)
  p <- ggplot(hourly_data, aes(x = Hour, y = Shown, fill = Key, text = Tip)) +
    geom_col() +
    geom_text(aes(y = Shown + max(Shown) * 0.04, label = Mark), size = 6, color = "#00205B", show.legend = FALSE) +
    scale_fill_manual(values = setNames(c("#00205B", small_color), c("Number of charges", small_key))) +
    scale_x_continuous(breaks = ticks, labels = hour_label(ticks)) +
    theme_minimal(base_size = 13) +
    labs(x = "", y = "Charges", fill = "")
  to_plotly(p, tooltip = "text")
}

# Describes the busiest 3-hour window. n_total includes records without a usable time.
busiest_window_text <- function(hours, n_total) {
  if (length(hours) < min_count) return("Too few records have a usable time in this selection.")

  counts <- tabulate(hours + 1, nbins = 24)
  # Charges in each 3-hour window, wrapping past midnight
  windows <- sapply(0:23, function(h) sum(counts[((h + 0:2) %% 24) + 1]))
  start <- which.max(windows) - 1
  busiest <- windows[start + 1]
  if (is_small(busiest)) return("No 3-hour window has 5 or more records, so none stands out.")

  left_out <- n_total - length(hours)
  paste0(
    "The busiest 3-hour window in this selection is ", hour_label(start), " to ", hour_label(start + 3),
    ", with ", busiest, " of ", length(hours), " records (", round(100 * busiest / length(hours)), "%). ",
    "If records were spread evenly, any 3-hour window would hold about 13%. ",
    if (left_out > 0) paste0("Records without a usable time are left out (", count_label(left_out), "). ") else "",
    if (length(hours) < 30) "With this few records, the pattern could easily be chance." else ""
  )
}

# Weekly bars for one semester, monthly bars across all of them
period_chart <- function(df, semester, dashboard) {
  if (nrow(df) == 0) return(NULL)
  single <- semester != "All Semesters"
  unit <- if (single) "week" else "month"

  days <- dashboard$all_days %>% filter(Day >= min(dashboard$coverage$Start), Day <= max(dashboard$coverage$End))
  if (single) days <- days %>% filter(semester_of(Day) == semester)
  bins <- days %>%
    mutate(Bin = floor_date(Day, unit), Covered = Day %in% dashboard$covered_days$Day) %>%
    group_by(Bin) %>%
    summarise(PctCovered = mean(Covered))

  plot_data <- bins %>%
    left_join(df %>% group_by(Bin = floor_date(Date, unit)) %>% summarise(n = n(), Repeats = sum(SplitRepeat)), by = "Bin") %>%
    mutate(n = replace_na(n, 0), Repeats = replace_na(Repeats, 0)) %>%
    # Periods with no data at all are left blank rather than drawn as zero
    filter(PctCovered > 0) %>%
    transmute(Bin, Shown = shown_height(n), Mark = split_mark(n, Repeats),
              Key = case_when(is_small(n) ~ small_key, PctCovered < 1 ~ "Partly covered", TRUE ~ "Fully covered"),
              Tip = paste0(if (single) "Week of " else "", format(Bin, if (single) "%b %d" else "%b %Y"), ": ",
                           count_label(n), split_tip(n, Repeats), " (", round(100 * PctCovered), "% of days covered)"))

  p <- ggplot(plot_data, aes(x = Bin, y = Shown, fill = Key, text = Tip)) +
    geom_col() +
    geom_text(aes(y = Shown + max(Shown) * 0.04, label = Mark), size = 6, color = "#00205B", show.legend = FALSE) +
    scale_fill_manual(values = setNames(c("#00205B", "#5E84C0", small_color), c("Fully covered", "Partly covered", small_key))) +
    theme_minimal(base_size = 13) +
    labs(x = "", y = "Charges", fill = "")
  to_plotly(p, tooltip = "text")
}

# One line per season, so springs are compared with springs and the summer dip isn't mistaken for a trend.
# Semesters with a small count are left out, and lines break where a year is missing.
trend_chart <- function(df, coverage, narrow = FALSE) {
  trend <- coverage %>%
    inner_join(count(df, Semester), by = "Semester") %>%
    filter(n >= min_count) %>%
    mutate(PerWeek = n / (DaysCovered / 7), Reliable = PctCovered >= 0.5,
           Season = factor(word(Semester, 1), levels = names(season_colors)), Year = as.integer(word(Semester, 2)),
           Tip = paste0(Semester, ": ", round(PerWeek, 2), " per week (", n, " charges, ",
                        round(100 * PctCovered), "% of days covered)")) %>%
    arrange(Year) %>%
    group_by(Season) %>%
    mutate(Run = paste(Season, cumsum(Year - lag(Year, default = first(Year)) > 1))) %>%
    ungroup()
  if (nrow(trend) == 0) return(NULL)

  p <- ggplot(trend, aes(x = Year, y = PerWeek, color = Season, text = Tip)) +
    geom_line(aes(group = Run)) +
    geom_point(data = filter(trend, Reliable), size = 2.5) +
    geom_point(data = filter(trend, !Reliable), size = 2.5, shape = 1) +
    scale_color_manual(values = season_colors) +
    scale_x_continuous(breaks = seq(min(trend$Year), max(trend$Year), if (narrow) 3 else 1), minor_breaks = NULL) +
    expand_limits(y = 0) +
    theme_minimal(base_size = 13) +
    labs(x = "", y = "Charges per week", color = "")
  to_plotly(p, tooltip = "text")
}

# Charges per week side by side for a few semesters. Small counts get no bar, only a note in the tooltip.
comparison_chart <- function(df, semesters, coverage, narrow = FALSE) {
  df <- df %>% filter(Semester %in% semesters)
  if (nrow(df) < min_count) return(NULL)

  comp <- df %>%
    mutate(Charge = as.character(ChargeGroup)) %>%
    count(Semester, Charge) %>%
    complete(Semester, Charge, fill = list(n = 0)) %>%
    left_join(coverage %>% transmute(Semester, Weeks = DaysCovered / 7), by = "Semester") %>%
    mutate(PerWeek = if_else(n >= min_count, n / Weeks, 0)) %>%
    group_by(Charge) %>%
    mutate(Order = sum(PerWeek)) %>%
    ungroup() %>%
    arrange(Order, desc(Charge)) %>%
    transmute(Semester = factor(Semester, levels = rev(semesters)), Charge = factor(Charge, levels = unique(Charge)), PerWeek,
              Cell = if_else(is_small(n), "<5", ""),
              Tip = if_else(n >= min_count, paste0(Semester, " - ", Charge, ": ", round(PerWeek, 2), " per week (", n, " total)"),
                            paste0(Semester, " - ", Charge, ": ", count_label(n))))

  p <- ggplot(comp, aes(x = Charge, y = PerWeek, fill = Semester, text = Tip)) +
    geom_col(position = position_dodge(width = 0.9)) +
    geom_text(aes(y = PerWeek + max(PerWeek) * 0.025, label = Cell), position = position_dodge(width = 0.9),
              size = 3, color = "#4A5560", show.legend = FALSE) +
    scale_x_discrete(labels = function(x) fit_label(x, narrow)) +
    coord_flip() +
    scale_fill_manual(values = setNames(semester_colors[seq_along(semesters)], semesters)) +
    theme_minimal(base_size = 13) +
    labs(x = "", y = "Charges per week", fill = "")
  to_plotly(p, tooltip = "text")
}
