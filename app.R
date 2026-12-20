library(shiny)
library(leaflet)
library(sf)
library(tidyverse)

# CBC season: the year the count period starts (Dec base_year - Jan base_year + 1)
base_year <- 2026

# Load spatial data
sf_data <- readRDS("output/sb_cbc_areas.rds")

# Load encoded species query string(s)
source("species_groups.R", local = TRUE)

# Santa Barbara count circle (Audubon circle CASB): 7.5-mile radius around the
# Cathedral Oaks Rd overpass of Hwy 154
circle_center <- c(lng = -119.7627, lat = 34.4512)
circle_crs <- paste0(
  "+proj=aeqd +lat_0=", circle_center[["lat"]],
  " +lon_0=", circle_center[["lng"]], " +datum=WGS84 +units=m"
)
count_circle <- st_sfc(st_point(c(0, 0)), crs = circle_crs) %>%
  st_buffer(7.5 * 1609.344, nQuadSegs = 90) %>%
  st_transform(4326)

# Map extent showing every area and the whole count circle
full_extent <- st_bbox(c(st_geometry(sf_data), count_circle))

fit_full_extent <- function(map) {
  fitBounds(
    map,
    lng1 = as.numeric(full_extent$xmin),
    lat1 = as.numeric(full_extent$ymin),
    lng2 = as.numeric(full_extent$xmax),
    lat2 = as.numeric(full_extent$ymax)
  )
}

# Earlier spellings of renamed areas, so links shared before the rename still work
area_aliases <- c(
  "North SB--Calvary Cemetary" = "North SB--Calvary Cemetery",
  "Mountains--East Camino Cielo--between 154 and Paintyed Cave Road" =
    "Mountains--East Camino Cielo--between 154 and Painted Cave Road",
  "Mountains--East Camino Cielo--betwen Arroyo Burro trailhead and La Cumbre Peak" =
    "Mountains--East Camino Cielo--between Arroyo Burro trailhead and La Cumbre Peak",
  "South Goleta--Attascadero Creek--Ward to Patterson" =
    "South Goleta--Atascadero Creek--Ward to Patterson",
  "Montecito--Central Monetcito" = "Montecito--Central Montecito"
)

# The app's own address path. shinyapps.io serves the page with a base address
# holding a per-session worker id ("_w_<id>/"), so a relative link written to
# the address bar would pick that id up; an absolute path does not. Ids already
# present (from a link copied while they were being added) are removed.
app_path <- function(session) {
  gsub("_w_[0-9a-f]+/", "", session$clientData$url_pathname)
}

# An area description as its text followed by any URLs it contains as named links
render_description <- function(description) {
  if (is.na(description) || !nzchar(trimws(description))) {
    return(tags$p("No description for this area."))
  }
  url_pattern <- "https?://[^\\s<]+"
  urls <- str_extract_all(description, url_pattern)[[1]]
  text <- str_squish(str_remove_all(description, url_pattern))
  links <- lapply(urls, function(url) {
    label <- if (str_detect(url, fixed("alltrails.com"))) {
      "AllTrails page"
    } else if (str_detect(url, fixed("ebird.org/hotspot"))) {
      "eBird hotspot page"
    } else {
      url
    }
    tags$a(href = url, target = "_blank", rel = "noopener noreferrer", label)
  })
  tagList(
    if (nzchar(text)) tags$p(text),
    if (length(links) > 0) {
      tags$p(Reduce(function(shown, link) tagList(shown, " \u00b7 ", link), links))
    }
  )
}

ui <- fluidPage(
  tags$head(
    includeHTML("google-analytics.Rhtml"),
    # The map fills the window height; on narrow screens, where the sidebar
    # stacks above it, it takes part of the screen so the page still scrolls
    tags$style(HTML("
      /* Keep the text cursor on the same line as the selected area name, even
         when the name wraps or fills the line: otherwise the field is taller
         while focused, and the Reset map button moves away mid-click when the
         field loses focus */
      .selectize-control.single .selectize-input > .item { display: inline; }
      .selectize-control.single .selectize-input.has-items > input { margin-right: -4px !important; }
      #map { min-height: 400px; }
      @media (max-width: 767px) {
        #map { height: 60vh !important; }
      }
    "))
  ),
  titlePanel("Santa Barbara CBC Areas"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Select an area:"),
      selectInput(
        inputId = "polygon_select",
        label = NULL,
        # The empty-valued choice is shown as grayed-out placeholder text
        choices = c("Type a name or click the map" = "", sf_data$Name),
        selected = ""
      ),
      actionButton("reset_map", "Reset map"),
      hr(),
      h4("Area description"),
      uiOutput("description_text"),
      hr(),
      h4("eBird hotspot information"),
      uiOutput("hotspot_links"),
      hr(),
      h4("Target species"),
      uiOutput("recent_observations")
    ),
    mainPanel(
      leafletOutput("map", width = "100%", height = "calc(100vh - 140px)")
    )
  ),
  
  tags$footer(
    style = "position: relative; margin-top: 20px; width: 100%; background-color: #f8f9fa; padding: 10px; text-align: center; font-size: 12px; color: #6c757d;",
    tags$a(
      href = "https://santabarbaraaudubon.org/santa-barbara-christmas-bird-count/",
      target = "_blank",
      "More information about Santa Barbara County Christmas Bird Count circles"
    )
  )
)

server <- function(input, output, session) {
  selected_birdview_url <- reactiveVal(NULL)
  
  # Handle query string on load
  observe({
    query <- parseQueryString(session$clientData$url_search)
    if (!is.null(query$area)) {
      decoded_area <- URLdecode(query$area)
      if (decoded_area %in% names(area_aliases)) {
        decoded_area <- area_aliases[[decoded_area]]
      }
      if (decoded_area %in% sf_data$Name) {
        updateSelectInput(session, "polygon_select", selected = decoded_area)
      } else {
        updateQueryString(app_path(session), mode = "replace")
      }
    }
  })

  # Keep the address bar in step with the selection, so the page URL is always
  # a shareable link to the selected area
  observeEvent(input$polygon_select, {
    if (isTruthy(input$polygon_select)) {
      updateQueryString(
        paste0(app_path(session), "?area=", URLencode(input$polygon_select, reserved = TRUE)),
        mode = "replace"
      )
    } else {
      updateQueryString(app_path(session), mode = "replace")
    }
  }, ignoreInit = TRUE)
  
  # Render the map
  output$map <- renderLeaflet({
    leaflet(sf_data) %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satellite View") %>%
      addTiles(group = "Street View") %>%
      # Count circle: a thin white line over a faint dark one, so it shows on
      # both the satellite and the street basemap
      addPolylines(
        data = st_cast(count_circle, "LINESTRING"),
        color = "black",
        weight = 3,
        opacity = 0.3,
        group = "Count circle",
        options = pathOptions(interactive = FALSE)
      ) %>%
      addPolylines(
        data = st_cast(count_circle, "LINESTRING"),
        color = "white",
        weight = 1,
        opacity = 0.9,
        group = "Count circle",
        options = pathOptions(interactive = FALSE)
      ) %>%
      addPolygons(
        data = sf_data,
        color = "blue",
        fillColor = "lightblue",
        fillOpacity = 0.5,
        weight = 1,
        label = ~Name,
        popup = ~Name,
        layerId = ~Name,
        highlight = highlightOptions(weight = 3, color = "red", bringToFront = TRUE)
      ) %>%
      addLayersControl(
        baseGroups = c("Satellite View", "Street View"),
        overlayGroups = "Count circle",
        options = layersControlOptions(collapsed = FALSE)
      ) %>%
      fit_full_extent()
  })
  
  # Click on a polygon to update the selectInput
  observeEvent(input$map_shape_click, {
    click <- input$map_shape_click
    req(click$id)
    updateSelectInput(session, "polygon_select", selected = as.character(click$id))
  })
  
  # Update based on polygon selection
  observeEvent(input$polygon_select, {
    # An empty value means no area is selected
    if (!isTruthy(input$polygon_select)) {
      selected_birdview_url(NULL)
      
      leafletProxy("map") %>%
        clearGroup("highlight")
    } else {
      selected_polygon <- sf_data %>% filter(Name == input$polygon_select)
      
      if (nrow(selected_polygon) > 0) {
        leafletProxy("map") %>%
          clearGroup("highlight") %>%
          addPolygons(
            data = selected_polygon,
            color = "red",
            fillColor = "red",
            fillOpacity = 0.5,
            weight = 3,
            group = "highlight",
            label = ~Name
          )
        
        bbox <- st_bbox(selected_polygon)
        leafletProxy("map") %>%
          fitBounds(
            lng1 = as.numeric(bbox$xmin),
            lat1 = as.numeric(bbox$ymin),
            lng2 = as.numeric(bbox$xmax),
            lat2 = as.numeric(bbox$ymax)
          )
      }
    }
  })
  
  output$description_text <- renderUI({
    if (!isTruthy(input$polygon_select)) {
      return(tags$p("Select an area to see its description."))
    }
    selected_polygon <- sf_data %>% filter(Name == input$polygon_select)
    req(nrow(selected_polygon) > 0)
    render_description(selected_polygon$Description[1])
  })
  
  output$hotspot_links <- renderUI({
    if (!isTruthy(input$polygon_select)) {
      return(HTML("<p>Select an area to see its eBird hotspots.</p>"))
    }
    selected_polygon <- sf_data %>% filter(Name == input$polygon_select)

    if (nrow(selected_polygon) > 0 && !is.na(selected_polygon$hyperlinks)) {
      HTML(paste0("<p>", selected_polygon$hyperlinks, "</p>"))
    } else {
      HTML("<p>No hotspots available for this area.</p>")
    }
  })
  
  # --- BirdView v5 URLs using coords_formatted as latlon ---
  output$recent_observations <- renderUI({
    if (!isTruthy(input$polygon_select)) {
      return(HTML("<p>Select an area to see its target species.</p>"))
    }
    selected_polygon <- sf_data %>% dplyr::filter(Name == input$polygon_select)
    
    if (nrow(selected_polygon) == 0) {
      return(HTML("<p>No recent observations available.</p>"))
    }
    
    ## 1) Build latlon parameter from coords_formatted ----
    # coords_formatted is plain: "lat,lon lat,lon lat,lon"
    latlon_raw <- as.character(selected_polygon$coords_formatted[1])
    
    # Encode: "," -> "%2C", " " -> "%20"
    latlon_param <- latlon_raw
    latlon_param <- gsub(",", "%2C", latlon_param, fixed = TRUE)
    latlon_param <- gsub(" ", "%20", latlon_param, fixed = TRUE)
    
    ## 2) Get centroid for map center (lat/lon) ----
    poly <- selected_polygon
    if (!is.na(sf::st_crs(poly)$epsg) && sf::st_crs(poly)$epsg != 4326) {
      poly <- sf::st_transform(poly, 4326)
    }
    centroid <- sf::st_centroid(poly$geometry)
    cc <- sf::st_coordinates(centroid)
    lon <- cc[1]
    lat <- cc[2]
    zoom <- 9.5
    
    ## 3) Species query ----
    species_query <- species_groups[["dec_jan_special"]]
    
    ## 4) Base BirdView v5 URL ----
    base_url <- paste0(
      "https://s3.us-west-1.amazonaws.com/membot.com/BirdView.html?v=5",
      "&county=Santa%20Barbara%20Central%20Coast%20California%20United%20States%20(US)%20North%20America"
    )
    
    ## 5) Build the two URLs ----
    recent_url <- paste0(
      base_url,
      "&latlon=", latlon_param,
      "&withinArea=1",
      "&source=eBird%20checklists",
      "&", species_query,
      "&photosOnly=0",
      "&otherTaxa=0",
      "&latin=0",
      "&loc=",
      "&hotspotsOnly=0",
      "&nearby=0",
      "&date=", base_year, "-Dec%20-%20", base_year + 1, "-Jan",
      "&birder=",
      "&groupMode=checklists",
      "&listby=taxon",
      "&lat=", lat,
      "&lon=", lon,
      "&zoom=", zoom
    )
    
    dec_jan_url <- paste0(
      base_url,
      "&latlon=", latlon_param,
      "&withinArea=1",
      "&source=eBird%20checklists",
      "&", species_query,
      "&photosOnly=0",
      "&otherTaxa=0",
      "&latin=0",
      "&loc=",
      "&hotspotsOnly=0",
      "&nearby=0",
      "&date=Dec-Jan",
      "&birder=",
      "&groupMode=checklists",
      "&listby=taxon",
      "&lat=", lat,
      "&lon=", lon,
      "&zoom=", zoom
    )
    
    tagList(
      tags$p(tags$a(
        href = recent_url,
        target = "_blank",
        "Recent observations of target species"
      )),
      tags$p(tags$a(
        href = dec_jan_url,
        target = "_blank",
        "All December-January records of target species"
      )),
      # BirdView needs this setting for some results, and it can't be set
      # through the link
      helpText("In BirdView, check the 32GB box (top left) for results to display correctly.")
    )
  })
  
  observeEvent(input$reset_map, {
    updateSelectInput(session, "polygon_select", selected = "")
    leafletProxy("map") %>%
      clearGroup("highlight") %>%
      fit_full_extent()
    selected_birdview_url(NULL)
  })
}

shinyApp(ui, server)