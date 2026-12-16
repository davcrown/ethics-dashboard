# Connects the filters to the charts. Takes the list made by load_dashboard().

build_server <- function(dashboard) {
  crime_data <- dashboard$crime
  location_coords <- dashboard$coords

  function(input, output, session) {
    # TRUE on phone-sized screens
    narrow <- reactive(isTRUE(input$narrow))

    tick <- function(id, choices) updateCheckboxGroupInput(session, id, selected = choices)
    observeEvent(input$allLocations, tick("locGroupFilter", names(location_groups)))
    observeEvent(input$noLocations, tick("locGroupFilter", character(0)))
    observeEvent(input$allChargeGroups, tick("chargeGroupFilter", names(charge_groups)))
    observeEvent(input$noChargeGroups, tick("chargeGroupFilter", character(0)))

    reset_filters <- function() {
      updateCheckboxInput(session, "splitsOnce", value = FALSE)
      tick("locGroupFilter", names(location_groups))
      tick("chargeGroupFilter", names(charge_groups))
    }
    observeEvent(input$resetFilters, reset_filters())
    observeEvent(input$resetEmpty, reset_filters())  # the button in the notice shown when nothing matches

    observeEvent(input$aboutLink, updateTabsetPanel(session, "mainTabs", selected = "About"))

    semester_data <- reactive({
      if (input$semesterFilter == "All Semesters") return(crime_data)
      crime_data %>% filter(Semester == input$semesterFilter)
    })

    # Every filter except "Count each split report once". Sensitive charges (see privacy.R) are only counted for the
    # whole campus, so that filtering by place can't show where they happened.
    whole_campus <- reactive(all(names(location_groups) %in% input$locGroupFilter))
    match_filters <- function(df) {
      groups <- if (whole_campus()) input$chargeGroupFilter else setdiff(input$chargeGroupFilter, sensitive_charge_groups)
      df %>% filter(ChargeGroup %in% groups, LocationGroup %in% input$locGroupFilter)
    }
    drop_repeats <- function(df) if (input$splitsOnce) df %>% filter(!SplitRepeat) else df

    matched_data <- reactive(match_filters(semester_data()))
    # Too small a selection counts as empty
    filtered_data <- reactive({
      df <- drop_repeats(matched_data())
      if (nrow(df) < min_count) df[0, ] else df
    })
    # What may be broken down by place, time or outcome
    breakdown_data <- reactive(for_breakdown(filtered_data()))
    # Comparison always shows every semester, ignoring the semester picker
    comparison_data <- reactive(drop_repeats(match_filters(crime_data)))

    # Records with a usable hour, on the chosen basis
    timed_data <- reactive(breakdown_data() %>% filter(!is.na(.data[[input$hourBasis]])))
    selected_hours <- reactive(timed_data()[[input$hourBasis]])

    # Let the page hide a tab's charts when there is nothing to show
    output$hasData <- reactive(nrow(filtered_data()) > 0)
    output$hasComparison <- reactive(nrow(comparison_data()) >= min_count)
    outputOptions(output, "hasData", suspendWhenHidden = FALSE)
    outputOptions(output, "hasComparison", suspendWhenHidden = FALSE)

    # Above the tabs: why nothing is shown, or that split reports affect the counts
    output$dataNotice <- renderUI({
      if (nrow(filtered_data()) == 0) {
        reason <- empty_reason(nrow(matched_data()), input$locGroupFilter, input$chargeGroupFilter, input$semesterFilter)
        return(div(class = "notice notice-empty",
                   p(strong("No charges to show. "), reason),
                   actionButton("resetEmpty", "Reset filters", icon = icon("rotate-left"), class = "btn-sm")))
      }
      split_notice(for_breakdown(matched_data()), input$splitsOnce, marked = input$mainTabs %in% c("Overview", "Trends"))
    })
    observeEvent(input$toggleSplits, updateCheckboxInput(session, "splitsOnce", value = !input$splitsOnce))

    output$mapTitle <- renderText(paste0("Where charges were reported, ", input$semesterFilter))

    output$filterSummary <- renderText({
      df <- filtered_data()
      paste0(input$semesterFilter, ": ",
             if (nrow(df) == 0) "too few charges to show" else
               paste(count_label(nrow(df)), "charges in", count_label(n_distinct(df$CaseNumber)), "cases"),
             # Only mentions filters that narrow the selection
             if (length(input$locGroupFilter) < length(location_groups))
               paste0(" | ", length(input$locGroupFilter), " of ", length(location_groups), " location groups") else "",
             if (length(input$chargeGroupFilter) < length(charge_groups))
               paste0(" | ", length(input$chargeGroupFilter), " of ", length(charge_groups), " charge groups") else "",
             if (input$splitsOnce) " | split reports counted once" else "")
    })

    mapped_charges <- reactive(breakdown_data() %>% select(Location, LocationGroup) %>% inner_join(location_coords, by = "Location"))

    # Says that circles are out of view, but not how many charges they hold: panning would reveal hidden counts
    output$unmappedNote <- renderText({
      mapped <- mapped_charges()
      if (nrow(breakdown_data()) == 0) return("There are too few charges in this selection to show on the map.")
      view <- input$campusMap_bounds
      outside <- !is.null(view) && !all(in_frame(mapped$Longitude, mapped$Latitude, view))
      paste(if (outside) "Some circles are outside the current view." else "",
            "Charges that are Off Campus, at an unknown location, or at a location without map coordinates are not on the map.",
            "Circle color shows the location group; click a circle for its most common charges.")
    })

    # The base map is drawn once; only the markers are redrawn when filters change
    output$campusMap <- renderLeaflet(base_map())
    # The map isn't drawn until its tab is first opened, and markers sent before then would be lost
    map_ready <- reactiveVal(FALSE)
    observeEvent(input$campusMap_bounds, map_ready(TRUE), once = TRUE)
    observe({
      req(map_ready())
      draw_markers(leafletProxy("campusMap"), breakdown_data(), dashboard, narrow())
    })
    output$mapLegend <- renderUI(map_legend(as.character(mapped_charges()$LocationGroup)))

    # The view is kept unless the location groups change or no circle would be visible. Waits for the map tab to be
    # open, because a hidden map can't be framed.
    framed_groups <- names(location_groups)
    observe({
      req(map_ready(), input$mainTabs == "Map")
      places <- mapped_charges()
      groups <- input$locGroupFilter
      view <- isolate(input$campusMap_bounds)
      if (!setequal(framed_groups, groups) || !any(in_frame(places$Longitude, places$Latitude, view))) {
        framed_groups <<- groups
        frame_map(leafletProxy("campusMap"), places)
      }
    })
    observeEvent(input$showAllPlaces, frame_map(leafletProxy("campusMap"), mapped_charges(), everywhere = TRUE))

    # Draws a chart and its text version
    show_chart <- function(id, make_chart, empty = "Too few charges in this selection to show here.") {
      chart <- reactive(make_chart())
      output[[id]] <- renderPlotly({
        validate(need(chart(), empty))
        chart()
      })
      output[[paste0(id, "Text")]] <- renderText(chart_text(chart()))
    }

    output$overviewCards <- renderUI({
      req(nrow(filtered_data()) > 0)
      overview_cards(filtered_data(), comparison_data(), input$semesterFilter, dashboard$coverage)
    })
    output$periodTitle <- renderText(paste("Charges reported per", if (input$semesterFilter == "All Semesters") "month" else "week"))

    show_chart("chargeChart", function() ranked_bars(filtered_data()$ChargeGroup, filtered_data()$SplitRepeat, "#A8860B", narrow()))
    show_chart("barChart", function() ranked_bars(breakdown_data()$LocationGroup, breakdown_data()$SplitRepeat, "#00205B", narrow()))
    show_chart("dispoChart", function() ranked_bars(breakdown_data()$OutcomeGroup, breakdown_data()$SplitRepeat, "#00205B", narrow()))
    show_chart("crossChart", function() cross_chart(breakdown_data(), input$locGroupFilter, input$chargeGroupFilter))
    show_chart("linePlot", function() hourly_chart(selected_hours(), timed_data()$SplitRepeat, narrow()),
               "Too few of these records have a usable time. Try the other \"Hour based on\" choice.")
    output$peakText <- renderText(busiest_window_text(selected_hours(), nrow(breakdown_data())))
    show_chart("weeklyPlot", function() period_chart(breakdown_data(), input$semesterFilter, dashboard))
    show_chart("trendPlot", function() trend_chart(comparison_data(), dashboard$coverage, narrow()))
    show_chart("comparisonPlot", function() {
      comparison_chart(comparison_data(), input$compareSemesters, dashboard$coverage, narrow())
    }, "Nothing to compare. Pick at least one semester that has enough matching charges.")

    output$sourcesTable <- renderDT(sources_table(dashboard$wayback))
    output$coverageTable <- renderTable(coverage_table(dashboard$coverage))
  }
}
