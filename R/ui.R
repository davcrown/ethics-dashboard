# Page layout. Takes the list made by load_dashboard().

# Collapsible sidebar section (native <details>, open by default when open = TRUE)
filter_section <- function(title, ..., open = FALSE, scroll = FALSE) {
  tags$details(class = "filter-section", open = if (open) NA else NULL,
               tags$summary(title), div(class = paste("filter-body", if (scroll) "filter-scroll"), ...))
}

# Select All / Clear All buttons for a checkbox list
all_none_buttons <- function(all_id, none_id, what) {
  div(style = "margin-bottom: 8px;",
      actionButton(all_id, "Select All", class = "btn-xs", `aria-label` = paste("Select All", what)),
      actionButton(none_id, "Clear All", class = "btn-xs", `aria-label` = paste("Clear All", what)))
}

# A chart under its heading, plus the same numbers as text for screen readers (see chart_text). wide = TRUE keeps the
# chart readable on phones by letting it scroll sideways.
chart_output <- function(id, title, height = "400px", wide = FALSE) {
  div(class = "chart-block",
      h2(class = "h4", title),
      div(class = if (wide) "chart-scroll", `aria-hidden` = "true", div(class = if (wide) "chart-wide", plotlyOutput(id, height = height))),
      div(class = "sr-only", textOutput(paste0(id, "Text"))))
}

# Hides a tab's charts when nothing matches the filters; the notice above the tabs says why
when_data <- function(...) conditionalPanel("output.hasData", ...)

# Button that folds the filter sidebar away and gives its width to the charts. Folding only hides the
# filters, so they keep their values; the resize event makes the open map or chart fill the new width.
sidebar_toggle <- function() {
  tagList(
    tags$button(id = "sidebarToggle", type = "button", class = "btn btn-default btn-sm",
                `aria-expanded` = "true", `aria-controls` = "filterSidebar",
                icon("sliders"), tags$span(class = "toggle-label", "Hide filters")),
    tags$script(HTML("
      $(document).on('click', '#sidebarToggle', function() {
        var folded = $('#filterLayout').toggleClass('filters-folded').hasClass('filters-folded');
        $(this).attr('aria-expanded', String(!folded)).find('.toggle-label').text(folded ? 'Show filters' : 'Hide filters');
        window.dispatchEvent(new Event('resize'));
      });
      // On phones the filters would push the charts off the first screen, so they start folded
      $(function() { if (window.innerWidth < 768) $('#sidebarToggle').trigger('click'); });
      // Tells the server when the screen is phone sized, so it can shorten labels
      $(document).on('shiny:connected', function() {
        var phone = window.matchMedia('(max-width: 767px)');
        var send = function() { Shiny.setInputValue('narrow', phone.matches); };
        send();
        phone.addEventListener('change', send);
      });
    "))
  )
}

build_ui <- function(dashboard) {
  crime_data <- dashboard$crime
  coverage <- dashboard$coverage

  # Newest semester first; it is the default selection
  semesters <- coverage$Semester
  semester_choices <- setNames(semesters, paste0(semesters, " (", round(100 * coverage$PctCovered), "% of days covered)"))

  fluidPage(
    lang = "en",
    title = "Rice University (RUPD) Safety Analytics",
    theme = shinythemes::shinytheme("flatly"),
    tags$head(tags$style(HTML("
      .filter-section { margin-bottom: 12px; }
      .filter-section > summary { display: list-item; cursor: pointer; font-weight: bold; padding: 4px 0; }
      .filter-scroll { max-height: 220px; overflow-y: auto; }
      .filter-body .control-label { position: absolute; width: 1px; height: 1px; overflow: hidden; clip: rect(0, 0, 0, 0); }
      .filter-body { position: relative; border: 1px solid #ddd; padding: 8px 10px;
                     background: #fff; border-radius: 4px; margin-top: 4px; }
      .filter-body .checkbox { margin-top: 2px; margin-bottom: 2px; }
      .filter-body .shiny-options-group { margin-top: 0 !important; } .filter-body .form-group { margin-bottom: 0; }
      .filter-summary { font-size: 13px; color: #2C3E50; background: #EAF0F7; padding: 8px 10px; border-radius: 4px; }
      .filter-bar { display: flex; flex-wrap: wrap; align-items: center; gap: 10px; margin-bottom: 12px; }
      .filters-folded > .row > .col-sm-3 { display: none; }
      .filters-folded > .row > .col-sm-9 { width: 100%; }
      .about-section li { margin-bottom: 6px; }
      /* Colors below keep text at 4.5:1 contrast or better */
      a { color: #1B4F9C; } a:hover, a:focus { color: #00205B; }
      .text-muted { color: #595F66; }
      .help-block { color: #4A5560; }
      .page-intro a, .help-block a, .notice a { text-decoration: underline; }
      .nav-tabs > li > a { color: #1B4F9C; }
      .btn-default { background-color: #52616B; border-color: #52616B; color: #fff; }
      .btn-default:hover, .btn-default:focus, .btn-default:active { background-color: #3B474F; border-color: #3B474F; color: #fff; }
      a:focus-visible, button:focus-visible, summary:focus-visible, input:focus-visible,
      path.leaflet-interactive:focus-visible { outline: 3px solid #1B4F9C; outline-offset: 2px; }
      .skip-link { position: absolute; left: -9999px; }
      .skip-link:focus { position: static; }
      .notice { background: #FFF8E1; border-left: 4px solid #A8860B; padding: 10px 14px; margin-bottom: 12px; color: #2C3E50; }
      .stat-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(165px, 1fr)); gap: 12px; margin: 16px 0; }
      .stat-card { background: #F4F6F9; border-radius: 4px; padding: 12px 14px; }
      .stat-label, .stat-detail { font-size: 13px; color: #4A5560; }
      .stat-value { font-size: 24px; line-height: 1.25; color: #00205B; margin: 2px 0; }
      .chart-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(min(100%, 420px), 1fr)); gap: 8px 24px; }
      .chart-grid > div { min-width: 0; }
      .chart-block { margin-top: 20px; }
      .map-legend { list-style: none; padding: 0; margin: 10px 0; display: flex; flex-wrap: wrap; gap: 4px 16px; font-size: 13px; }
      .swatch { display: inline-block; width: 12px; height: 12px; border-radius: 50%; margin-right: 6px; }
      .table-scroll { overflow-x: auto; }
      @media (max-width: 767px) {
        h1.h2 { font-size: 24px; margin-top: 12px; }
        .nav-tabs > li > a { padding: 10px 8px; margin-right: 0; }
        .stat-grid { grid-template-columns: 1fr 1fr; gap: 8px; }
        .stat-card { padding: 10px; }
        .stat-value { font-size: 19px; }
        #campusMap { height: 60vh !important; }
        .chart-scroll { overflow-x: auto; }
        .chart-wide { min-width: 640px; }
        .wide-only { display: none; }
      }
      .notice-empty { background: #EAF0F7; border-left-color: #1B4F9C; }
    "))),
    h1(class = "h2", "Rice University (RUPD) Safety Analytics"),
    p(class = "text-muted page-intro",
      "Data through ", strong(format(max(crime_data$Date), "%B %d, %Y")), " | Source: ",
      a("RUPD Daily Crime Log", href = "https://rupdadmin.rice.edu/crimelog/unskinned/", target = "_blank"),
      " | ", actionLink("aboutLink", "About this data & its limitations")),

    div(class = "filter-bar", sidebar_toggle(), div(class = "filter-summary", textOutput("filterSummary"))),

    div(id = "filterLayout", sidebarLayout(
      sidebarPanel(
        id = "filterSidebar",
        width = 3,
        selectInput("semesterFilter", "Semester:", choices = c(semester_choices, "All Semesters"),
                    selected = semesters[1]),
        filter_section("Location Groups", open = TRUE,
                       all_none_buttons("allLocations", "noLocations", "location groups"),
                       checkboxGroupInput("locGroupFilter", label = "Location groups",
                                          choices = names(location_groups), selected = names(location_groups))),
        filter_section("Charge Groups",
                       all_none_buttons("allChargeGroups", "noChargeGroups", "charge groups"),
                       checkboxGroupInput("chargeGroupFilter", label = "Charge groups",
                                          choices = names(charge_groups), selected = names(charge_groups))),
        helpText("Sexual offenses and harassment, stalking & hate charges are only counted for the whole campus, so unticking
                 a location group leaves them out."),
        checkboxInput("splitsOnce", "Count each split report once"),
        actionButton("resetFilters", "Reset filters", icon = icon("rotate-left"), class = "btn-default btn-sm"),
        helpText("These filters apply to every tab except About.")
      ),

      mainPanel(
        width = 9,
        conditionalPanel("input.mainTabs != 'About'",
                         div(`aria-live` = "polite", uiOutput("dataNotice"))),
        tabsetPanel(
          id = "mainTabs",
          tabPanel("Overview",
                   when_data(
                     uiOutput("overviewCards"),
                     div(class = "chart-grid",
                         chart_output("chargeChart", "Charges by type"),
                         chart_output("barChart", "Charges by place")),
                     helpText("Places where more people live or work usually have more reports, so these counts don't show how safe a place is.
                              To protect people's privacy, counts from 1 to 4 appear as \"fewer than 5\", and the place and outcome
                              charts leave out sexual offenses and harassment, stalking & hate charges."),
                     chart_output("dispoChart", "Case outcomes"),
                     filter_section("What the outcomes mean",
                       p("This chart shows the RUPD disposition (status) of the charges in the current selection.
                         Similar dispositions are combined (for example, County and City Citations under Citation)."),
                       p("Common statuses include Open/Active (Investigation ongoing), Cleared (Resolved), and Judicial Referral (Sent to Dean of Students).
                         The status Referred to by Internal Agency includes reports that RUPD has received from other campus authorities such as the SAFE Office."),
                       p("Older copies of the log used \"Active\" and \"Inactive\" for what are now \"Open/Active\" and
                         \"Suspended/Inactive\", so those are combined. For cases with several charges, the log lists one outcome
                         per charge; when the number of outcomes doesn't match the number of charges, the most decisive outcome
                         (e.g. an arrest over a citation) is used.")))),

          tabPanel("Map",
                   h2(class = "h4", textOutput("mapTitle", inline = TRUE)),
                   tags$a(class = "skip-link", href = "#mapNote", "Skip past the map"),
                   div(role = "region", `aria-label` = "Campus map of reported charges",
                       leafletOutput("campusMap", height = "620px")),
                   uiOutput("mapLegend"),
                   div(id = "mapNote", tabindex = "-1",
                       helpText(textOutput("unmappedNote", inline = TRUE), actionLink("showAllPlaces", "Zoom to every location"))),
                   when_data(chart_output("crossChart", "Where each kind of charge happens", "500px", wide = TRUE),
                             helpText("Leaves out sexual offenses and harassment, stalking & hate charges, which are only shown as campus-wide totals."))),

          tabPanel("Trends",
                   when_data(
                     chart_output("weeklyPlot", textOutput("periodTitle", inline = TRUE)),
                     chart_output("linePlot", "Charges by hour of day"),
                     radioButtons("hourBasis", "Hour based on:", inline = TRUE,
                                  choices = c("Time reported" = "HourReported",
                                              "Time occurred (when known within 2 hours)" = "HourOccurred")),
                     wellPanel(textOutput("peakText")),
                     helpText("The weekly and hourly charts leave out sexual offenses and harassment, stalking & hate charges.")),
                   conditionalPanel("output.hasComparison",
                     hr(),
                     chart_output("trendPlot", "Charges per covered week, by season"),
                     helpText("Always includes every semester, whatever the Semester filter says. Semesters have different amounts of
                              data, so counts are shown as charges per covered week. Hollow points have less than half their days
                              covered and should be read with caution. Semesters with fewer than 5 matching charges are left out."),
                     chart_output("comparisonPlot", "Compare semesters", "550px"),
                     selectizeInput("compareSemesters", "Semesters to compare (up to 4):", choices = semesters,
                                    selected = head(semesters, 2), multiple = TRUE, options = list(maxItems = 4)),
                     helpText("The About tab shows how much of each semester the data covers."))),

          tabPanel("About",
                   div(class = "about-section",
                       h2(class = "h3", "About This Dashboard"),
                       p("This dashboard is meant to provide information using RUPD's daily crime log to students. This information
                         is not always well understood or widely known. This project seeks to make this data easily accessible and
                         understandable. Feel free to reach out to me at dac15@rice.edu for any questions or concerns."),
                       p("The purpose of this project is meant to develop awareness for students, faculty, and anyone concerned with the campus."),
                       h3(class = "h4", "Data Ethics & Limitations"),
                       tags$ul(
                         tags$li(strong("Source and gaps: "), "The data comes from the RUPD daily crime log, from ",
                                 format(min(coverage$Start), "%m/%d/%Y"), " to ", format(max(coverage$End), "%m/%d/%Y"),
                                 ". The log only shows about two months at a time, so data before Fall 2026 was recovered from copies of the
                                 log saved by the Internet Archive (Wayback Machine). Those copies were not saved often enough to cover every
                                 day, so some semesters have gaps. The tables below show how much of each semester is covered and link to
                                 every archived copy used."),
                         tags$li(strong("Out-of-date outcomes: "), "Dispositions for older cases reflect the last saved copy and may have changed since."),
                         tags$li(strong("Reporting delays: "), "Incidents are often reported well after they happen. The Trends tab
                                 can use either Time Reported or Time Occurred, but Time Occurred is only used when RUPD narrowed it to a
                                 window of two hours or less, so it covers fewer records."),
                         tags$li(strong("Small numbers: "), "Given the low number of crimes overall, no predictive insights should be drawn from this data."),
                         tags$li(strong("Split cases: "), "RUPD occasionally splits one report into several lettered cases, and each is counted
                                 separately here, as in the log. This can make a place or week look busier than it was, though some may be separate incidents
                                 reported together. Charts mark the bars most affected with an asterisk, and \"Count each split report once\" in the filters leaves out the repeats."),
                         tags$li(strong("Privacy: "), "The log is public, but this dashboard is meant to show patterns, not people. It has no list
                                 of cases, shows only broad charge groups, hides counts and selections smaller than 5, and counts sexual
                                 offenses and harassment, stalking & hate charges only in campus-wide totals."),
                         tags$li(strong("Population density: "), "Differences in incident rates at Residential Colleges are more closely tied to
                                 the population density of those areas than to any increased danger."),
                         tags$li(strong("Context: "), "Any location should be analyzed within the greater context of the surrounding area."),
                         tags$li(strong("Groups: "), "Charge and location groups were assigned for this dashboard to make charts readable;
                                 they are not official RUPD categories.")
                       )),

                   h2(class = "h3", "Sources"),
                   tags$ul(
                     tags$li(a("RUPD Daily Crime Log", href = "https://rupdadmin.rice.edu/crimelog/unskinned/", target = "_blank"),
                             " - the live log, collected with update_data.py. It only shows about the last two months."),
                     tags$li("Spring 2026 (03/01/2026 to 04/28/2026) - collected by hand from the same log."),
                     tags$li(a("Internet Archive Wayback Machine",
                               href = "https://web.archive.org/web/*/rupdadmin.rice.edu/crimelog/unskinned/", target = "_blank"),
                             " - saved copies of the log, used to recover earlier semesters. Each copy used is listed below."),
                     tags$li("Map coordinates - ",
                             a("OpenStreetMap contributors", href = "https://www.openstreetmap.org/copyright", target = "_blank"),
                             " (Open Database License), building and parking lot centers looked up in October and December 2026.")
                   ),
                   h3(class = "h4", "Data Coverage"),
                   helpText("How many days of each semester the collected data covers (Spring: January-May, Summer: June-July,
                            Fall: August-December). Days that haven't happened yet are not counted."),
                   div(class = "table-scroll", tableOutput("coverageTable")),
                   h3(class = "h4", "Archived Copies Used"),
                   helpText("Each link opens the crime log as the Internet Archive saved it on that date. \"Covers\" is the range
                            of report dates that copy showed. Ranges overlap so that no days are lost between copies;
                            gaps in the archive show up as missing days in the Data Coverage table above."),
                   DTOutput("sourcesTable"))
        )
      )
    ))
  )
}
