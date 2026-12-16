# The campus map

location_palette <- function() {
  colorFactor(
    c("#00205B", "#5E84C0", "#7C7E7F", "#2A9D8F", "#D1AD19", "#E76F51", "#8E5EA2", "#3B7D23", "#B5651D", "#BBBBBB"),
    levels = names(location_groups))
}

campus_frame <- list(west = -95.4125, south = 29.7120, east = -95.3950, north = 29.7230)

# Which points fall inside a frame (a list with west, south, east and north, like input$campusMap_bounds)
in_frame <- function(lng, lat, frame) lng >= frame$west & lng <= frame$east & lat >= frame$south & lat <= frame$north

# Framed on campus, without markers. The script lets circles be reached with Tab and opened with Enter or Space.
base_map <- function() {
  # Half zoom steps let small screens fit campus more closely
  leaflet(options = leafletOptions(zoomSnap = 0.5)) %>%
    addProviderTiles(providers$OpenStreetMap) %>%
    fitBounds(campus_frame$west, campus_frame$south, campus_frame$east, campus_frame$north) %>%
    htmlwidgets::onRender("function(el, x) {
      this.on('layeradd', function(e) {
        var circle = e.layer;
        if (!(circle instanceof L.CircleMarker)) return;
        setTimeout(function() {
          var path = circle.getElement && circle.getElement();
          if (!path) return;
          var tip = circle.getTooltip && circle.getTooltip();
          path.setAttribute('tabindex', '0');
          path.setAttribute('role', 'button');
          if (tip) path.setAttribute('aria-label', $('<div>').html(tip.getContent()).text());
          path.addEventListener('keydown', function(k) {
            if (k.key === 'Enter' || k.key === ' ') { k.preventDefault(); circle.openPopup(); }
          });
        }, 0);
      });
    }")
}

# Moves the map to campus when any of these places are there, otherwise (or when everywhere = TRUE) to all of them
frame_map <- function(proxy, places, everywhere = FALSE) {
  if (nrow(places) == 0) return()
  if (!everywhere && any(in_frame(places$Longitude, places$Latitude, campus_frame))) {
    fitBounds(proxy, campus_frame$west, campus_frame$south, campus_frame$east, campus_frame$north)
  } else {
    fitBounds(proxy, min(places$Longitude), min(places$Latitude), max(places$Longitude), max(places$Latitude),
              options = list(padding = c(40, 40), maxZoom = 16))
  }
}

# Replaces the markers and size legend on a map (a leafletProxy) with one circle per location. Circles are smaller on
# phones, where they would otherwise cover each other.
draw_markers <- function(proxy, df, dashboard, narrow = FALSE) {
  # Only charge groups with enough charges are named, and places with a small count get no breakdown
  map_data <- df %>%
    mutate(ChargeGroup = as.character(ChargeGroup)) %>%
    count(Location, LocationGroup, ChargeGroup) %>%
    group_by(Location, LocationGroup) %>%
    arrange(desc(n), .by_group = TRUE) %>%
    summarise(Total = sum(n), Named = paste0(htmltools::htmlEscape(ChargeGroup[n >= min_count]), ": ", n[n >= min_count],
                                             recycle0 = TRUE, collapse = "<br>"),
              Others = any(n < min_count), .groups = "drop") %>%
    mutate(Size = shown_height(Total), Small = is_small(Total), Label = paste0(Location, ": ", count_label(Total), " charges"),
           Popup = paste0("<b>", htmltools::htmlEscape(Location), "</b><br>", count_label(Total), " charges",
                          if_else(Named == "", "", paste0("<br>", Named)),
                          case_when(Small ~ "", Others & Named == "" ~ "<br>No one type has 5 or more",
                                    Others ~ "<br>Other types: fewer than 5 each", TRUE ~ ""))) %>%
    select(Location, LocationGroup, Size, Small, Label, Popup) %>%
    inner_join(dashboard$coords, by = "Location")

  palette <- location_palette()
  proxy <- proxy %>% clearMarkers() %>% clearControls()
  if (nrow(map_data) == 0) return()

  # Circle area is proportional to the count, relative to the busiest location; small counts are all the same size
  largest <- max(map_data$Size)
  size_of <- function(n) {
    if_else(n < min_count, if (narrow) 4 else 6, (if (narrow) 4 else 6) + (if (narrow) 11 else 22) * sqrt(n / largest))
  }
  legend_vals <- unique(c(if (largest >= min_count) c(largest, max(min_count, round(largest / 4))),
                          if (any(map_data$Small)) min_count - 1))
  size_legend <- paste0(
    "<div style='font-size:12px'><b>Charges</b>",
    paste0(sprintf("<div style='display:flex;align-items:center;margin:4px 0'>
                      <span style='display:inline-block;width:%1$dpx;height:%1$dpx;border-radius:50%%;
                      background:rgba(0,32,91,0.35);border:1px solid #00205B;margin-right:8px'></span>%2$s</div>",
                   as.integer(round(2 * size_of(legend_vals))), if_else(legend_vals < min_count, "Fewer than 5", as.character(legend_vals))),
           collapse = ""),
    "</div>")

  proxy %>%
    addCircleMarkers(data = map_data, lng = ~Longitude, lat = ~Latitude, radius = ~size_of(Size),
                     color = ~palette(LocationGroup), weight = 1, fillOpacity = 0.7,
                     label = ~Label, popup = ~Popup) %>%
    addControl(html = size_legend, position = "bottomleft")
}

# What each circle color means, shown under the map so it doesn't cover campus
map_legend <- function(groups) {
  groups <- intersect(names(location_groups), groups)
  if (length(groups) == 0) return(NULL)
  tags$ul(class = "map-legend", `aria-label` = "Circle colors",
          lapply(groups, function(g) tags$li(span(class = "swatch", style = paste0("background:", location_palette()(g))), g)))
}
