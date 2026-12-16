# Tables

sources_table <- function(wayback) {
  table_data <- wayback %>%
    arrange(desc(SavedOn)) %>%
    transmute(`Saved on` = SavedOn,
              `Covers reports from` = CoversFrom,
              `Covers reports to` = CoversTo,
              Link = paste0('<a href="', ArchiveURL, '" target="_blank">View archived copy</a>'))
  datatable(table_data, rownames = FALSE, escape = FALSE,
            options = list(pageLength = 10, scrollX = TRUE, order = list(list(0, "desc"))))
}

coverage_table <- function(coverage) {
  coverage %>%
    transmute(Semester,
              `First day` = format(Start, "%m/%d/%Y"),
              `Last day` = format(End, "%m/%d/%Y"),
              `Days covered` = DaysCovered,
              `Share of semester covered` = paste0(round(100 * PctCovered), "%"))
}
