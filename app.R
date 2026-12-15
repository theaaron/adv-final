library(shiny)
library(sf)
library(tidyverse)
library(leaflet)

zone_col <- "School"
crime_type_col <- NULL

schools <- st_read("./School_Boundaries/School_Boundaries.shp", quiet = TRUE) |>
  st_make_valid() |>
  st_transform(4326)

if (!zone_col %in% names(schools)) {
  stop("Set zone_col to one of: ", paste(names(schools), collapse = ", "))
}

schools <- schools |>
  mutate(
    zone    = .data[[zone_col]],
    zone_id = as.character(row_number()),
    area_km2 = as.numeric(st_area(geometry)) / 1e6
  )

crime_spatial <- read_csv("./crime.csv", show_col_types = FALSE) |>
  filter(!is.na(lon), !is.na(lat)) |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
  st_join(schools |> select(zone))

zone_choices <- sort(unique(schools$zone))
crime_types  <- if (!is.null(crime_type_col)) sort(unique(crime_spatial[[crime_type_col]])) else NULL

# ---- UI -------------------------------------------------------------------
ui <- navbarPage(
  "South Bend Neighborhood Insights",

  tabPanel(
    "School Zones",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        selectInput("zone", "School zone", choices = c("All zones", zone_choices)),
        helpText("Tip: click a zone on the map to select it."), # good? or adding too much and making it cluttered? -a
        if (!is.null(crime_types)) {
          selectInput("crime_type", "Crime type", choices = crime_types,
                      selected = crime_types, multiple = TRUE)
        },
        radioButtons("metric", "Color zones by",
                     choices = c("Crime count" = "n", "Crimes per km²" = "density")), # is there a better way to do this? maybe look at this again. -a
        checkboxInput("show_points", "Show individual crime points", value = FALSE),
        hr(),
        htmlOutput("summary")
      ),
      mainPanel(
        width = 9,
        leafletOutput("map", height = 550),
        br(),
        plotOutput("zone_bar", height = 350)
      )
    )
  ),

  tabPanel("Placeholder",
           h2("Placeholder")),
  tabPanel("Placeholder",
           h2("Placeholder")),
  tabPanel("Placeholder",
           h2("Placeholder"))
)

# ---- Server ---------------------------------------------------------------
server <- function(input, output, session) {

  filtered_crime <- reactive({
    d <- crime_spatial
    if (!is.null(crime_type_col) && !is.null(input$crime_type)) {
      d <- d |> filter(.data[[crime_type_col]] %in% input$crime_type)
    }
    d
  })

  zone_stats <- reactive({
    counts <- filtered_crime() |>
      st_drop_geometry() |>
      filter(!is.na(zone)) |>
      count(zone)
    schools |>
      left_join(counts, by = "zone") |>
      mutate(n = replace_na(n, 0L),
             density = n / area_km2)
  })


  # base map - i think maybe this should be dark. could be worth considering looking for something to make the zones stick out better. -a
  output$map <- renderLeaflet({
    bb <- st_bbox(schools)
    leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
      addProviderTiles(providers$Esri.WorldTopoMap) |>
      fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
  })

  observe({
    z     <- zone_stats()
    vals  <- z[[input$metric]]
    pal   <- colorNumeric("YlOrRd", domain = vals)
    unit  <- if (input$metric == "n") "crimes" else "crimes/km²"

    proxy <- leafletProxy("map") |>
      clearGroup("zones") |>
      clearControls() |>
      addPolygons(
        data = z, group = "zones", layerId = ~zone_id,
        fillColor = pal(vals), fillOpacity = 0.6,
        color = "white", weight = 1,
        label = sprintf("%s: %s %s", z$zone, round(vals, 1), unit),
        highlightOptions = highlightOptions(weight = 3, color = "#f03333", bringToFront = TRUE)
      ) |>
      addLegend("bottomright", pal = pal, values = vals, title = unit)
  })

  observe({
    proxy <- leafletProxy("map") |> clearGroup("points")
    if (isTRUE(input$show_points)) {
      pts <- filtered_crime()
      if (input$zone != "All zones") pts <- pts |> filter(zone == input$zone)
      proxy |> addCircleMarkers(data = pts, group = "points",
                                radius = 2, color = "red", stroke = FALSE,
                                fillOpacity = 0.6)
    }
  })

  observeEvent(input$zone, {
    proxy <- leafletProxy("map") |> clearGroup("selected")
    target <- if (input$zone == "All zones") schools else schools |> filter(zone == input$zone)
    bb <- st_bbox(target)
    proxy |> fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
    if (input$zone != "All zones") {
      proxy |> addPolylines(data = target, group = "selected", color = "#08306b", weight = 4)
    }
  })

  # click to zoom in
  observeEvent(input$map_shape_click, {
    id <- input$map_shape_click$id
    if (!is.null(id)) {
      updateSelectInput(session, "zone", selected = schools$zone[schools$zone_id == id])
    }
  })

  output$summary <- renderUI({
    z <- zone_stats() |> st_drop_geometry() |>
      group_by(zone) |> summarise(n = sum(n), area_km2 = sum(area_km2)) |>
      mutate(density = n / area_km2, rank = min_rank(desc(density)))

    if (input$zone == "All zones") {
      HTML(sprintf("<b>All zones</b><br>%s crimes across %d zones<br>
                    %s crimes outside any school zone",
                   format(sum(z$n), big.mark = ","), nrow(z),
                   format(sum(is.na(filtered_crime()$zone)), big.mark = ",")))
    } else {
      s <- z |> filter(zone == input$zone)
      HTML(sprintf("<b>%s</b><br>%s crimes<br>%.1f crimes per km²<br>
                    Rank %d of %d by density",
                   s$zone, format(s$n, big.mark = ","), s$density, s$rank, nrow(z)))
    }
  })

  output$zone_bar <- renderPlot({
    z <- zone_stats() |> st_drop_geometry() |>
      group_by(zone) |> summarise(n = sum(n), area_km2 = sum(area_km2)) |>
      mutate(density = n / area_km2,
             value = .data[[input$metric]],
             selected = zone == input$zone) |>
      slice_max(value, n = 15)

    ggplot(z, aes(x = value, y = fct_reorder(zone, value), fill = selected)) + 
      geom_col() +
      scale_fill_manual(values = c(`FALSE` = "grey60", `TRUE` = "#d7301f"), guide = "none") +
      labs(x = if (input$metric == "n") "Crimes" else "Crimes per km²", y = NULL,
           title = "Top 15 school zones") 
  })
}

shinyApp(ui = ui, server = server)