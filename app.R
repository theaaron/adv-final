library(shiny)
library(sf)
library(tidyverse)
library(leaflet)

# yes, i am adding an api key to this repo, i think it will be okay. 
carto_key  <- "cb1_5ria_1_949a0092180ddd0c88738a25"
carto_dark <- paste0("https://basemaps.cartocdn.com/dark_all/{z}/{x}/{y}.png?key=", carto_key)
carto_attr <- "&copy; OpenStreetMap contributors &copy; CARTO"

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
  mutate(crime_id = row_number())

# slider for schools zones
max_radius_m <- 1000
schools_m <- st_transform(schools, 32616)   # UTM 16N, units in meters
crime_m   <- st_transform(crime_spatial, 32616)

crime_school_pairs <- st_join(
  crime_m |> select(crime_id),
  schools_m |> select(zone_id, zone),
  join = st_is_within_distance, dist = max_radius_m, left = FALSE
)
crime_school_pairs$dist_m <- as.numeric(st_distance(
  crime_m[match(crime_school_pairs$crime_id, crime_m$crime_id), ],
  schools_m[match(crime_school_pairs$zone_id, schools_m$zone_id), ],
  by_element = TRUE
))
crime_school_pairs <- st_drop_geometry(crime_school_pairs)

zone_choices <- sort(unique(schools$zone))
crime_types  <- if (!is.null(crime_type_col)) sort(unique(crime_spatial[[crime_type_col]])) else NULL


# ---- 311 data - Blaine Fielder --------------------------------------------

calls <- read_csv(
  "./311_Phone_Call_Log_Mod.csv",
  show_col_types = FALSE
) |>
  mutate(call_date = as.Date(Call_Date))

department_choices <- sort(unique(calls$Department))


# ---- Census data - Nardine ------------------------------------------------

census <- st_read(
  "./Census_Data/2020_CensusData.shp",
  quiet = TRUE
) |>
  st_make_valid()

census_demo <- census |>
  mutate(
    school_age = A01001_3 + A01001_4 + A01001_5,
    school_age_pct = school_age / A00001_1 * 100,
    median_income = A14006_1,
    owner_occupied_pct = A10060_2 / A10060_1 * 100,
    below_200_pct = B13004_4 / B13004_1 * 100
  )

census_map_data <- census_demo |>
  st_transform(4326)


# ---- Street lights data ---------------------------------------------------

lights <- read_csv("./Street_Lights.csv", show_col_types = FALSE) |>
  select(lat = Lat, lon = Lon) |>
  filter(!is.na(lat), !is.na(lon))

light_crimes <- read_csv("./crime.csv", show_col_types = FALSE) |>
  select(lat, lon) |>
  filter(!is.na(lat), !is.na(lon))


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
        sliderInput("radius", "Include crimes within this distance of a school (m)",
                    min = 0, max = max_radius_m, value = 0, step = 50),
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


  # ---- 311 Service Requests - Blaine Fielder ------------------------------

  tabPanel(
    "311 Service Requests",

    sidebarLayout(
      sidebarPanel(
        width = 3,

        selectInput(
          "call_department",
          "Department",
          choices = c("All departments", department_choices)
        ),

        dateRangeInput(
          "call_dates",
          "Date range",
          start = min(calls$call_date, na.rm = TRUE),
          end = max(calls$call_date, na.rm = TRUE),
          min = min(calls$call_date, na.rm = TRUE),
          max = max(calls$call_date, na.rm = TRUE)
        ),

        hr(),

        htmlOutput("call_summary")
      ),

      mainPanel(
        width = 9,
        plotOutput("call_bar", height = 400),
        br(),
        plotOutput("call_trend", height = 350)
      )
    )
  ),


  # ---- Census & Demographics - Nardine ------------------------------------

  tabPanel(
    "Census & Demographics",

    sidebarLayout(
      sidebarPanel(
        width = 3,

        selectInput(
          "census_metric",
          "Choose demographic measure",
          choices = c(
            "School-aged population (5–17) %" = "school_age_pct",
            "Median household income" = "median_income",
            "Owner-occupied housing (%)" = "owner_occupied_pct",
            "Population below 200% of poverty (%)" = "below_200_pct"
          )
        ),

        hr(),

        htmlOutput("census_summary")
      ),

      mainPanel(
        width = 9,

        h3("St. Joseph County Census Tracts"),

        leafletOutput("census_map", height = 550),

        br(),

        plotOutput("census_chart", height = 400)
      )
    )
  ),


  # ---- Street Lights ------------------------------------------------------

  tabPanel(
    "Street Lights",

    sidebarLayout(
      sidebarPanel(
        width = 3,

        checkboxInput("show_lights", "Show street lights", value = TRUE),
        checkboxInput("show_crimes", "Show crimes", value = TRUE),

        hr(),
      ),

      mainPanel(
        width = 9,
        leafletOutput("lights_map", height = 650)
      )
    )
  )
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

  crimes_in_radius <- reactive({
    crime_school_pairs |>
      filter(dist_m <= input$radius, crime_id %in% filtered_crime()$crime_id)
  })


  zones_buffered <- reactive({
    if (input$radius == 0) return(schools)
    schools_m |>
      st_buffer(input$radius) |>
      mutate(area_km2 = as.numeric(st_area(geometry)) / 1e6) |>
      st_transform(4326)
  })

  zone_table <- reactive({
    counts <- crimes_in_radius() |>
      distinct(zone, crime_id) |>
      count(zone)
    zones_buffered() |>
      st_drop_geometry() |>
      group_by(zone) |>
      summarise(area_km2 = sum(area_km2)) |>
      left_join(counts, by = "zone") |>
      mutate(n = replace_na(n, 0L),
             density = n / area_km2,
             rank = min_rank(desc(density)))
  })

  zone_stats <- reactive({
    zones_buffered() |>
      select(zone, zone_id) |>
      left_join(zone_table(), by = "zone")
  })


  # base map - i think maybe this should be dark. could be worth considering looking for something to make the zones stick out better. -a
  output$map <- renderLeaflet({
    bb <- st_bbox(schools)
    leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
      addTiles(urlTemplate = carto_dark, attribution = carto_attr) |>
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

    # thin outline of the actual school boundary inside each radius
    if (input$radius > 0) {
      proxy |> addPolylines(data = schools, group = "zones",
                            color = "white", weight = 1, opacity = 0.9)
    }
  })

  observe({
    proxy <- leafletProxy("map") |> clearGroup("points")
    if (isTRUE(input$show_points)) {
      pts <- filtered_crime()
      if (input$zone != "All zones") {
        ids <- crimes_in_radius() |> filter(zone == input$zone) |> pull(crime_id)
        pts <- pts |> filter(crime_id %in% ids)
      }
      proxy |> addCircleMarkers(data = pts, group = "points",
                                radius = 2, color = "red", stroke = FALSE,
                                fillOpacity = 0.6)
    }
  })

  observeEvent(input$zone, {
    proxy <- leafletProxy("map") |> clearGroup("selected")
    target <- if (input$zone == "All zones") schools else schools |> filter(zone == input$zone)
    bb <- st_bbox(zones_buffered() |> filter(zone %in% target$zone))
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
    z <- zone_table()
    n_near  <- n_distinct(crimes_in_radius()$crime_id)
    n_other <- nrow(filtered_crime()) - n_near
    where   <- if (input$radius == 0) "inside a school zone" else
      sprintf("within %d m of a school", input$radius)

    if (input$zone == "All zones") {
      HTML(sprintf("<b>All zones</b><br>%s crimes %s<br>
                    %s crimes elsewhere",
                   format(n_near, big.mark = ","), where,
                   format(n_other, big.mark = ",")))
    } else {
      s <- z |> filter(zone == input$zone)
      HTML(sprintf("<b>%s</b><br>%s crimes<br>%.1f crimes per km²<br>
                    Rank %d of %d by density",
                   s$zone, format(s$n, big.mark = ","), s$density, s$rank, nrow(z)))
    }
  })

  output$zone_bar <- renderPlot({
    z <- zone_table() |>
      mutate(value = .data[[input$metric]],
             selected = zone == input$zone) |>
      slice_max(value, n = 15)

    ggplot(z, aes(x = value, y = fct_reorder(zone, value), fill = selected)) +
      geom_col() +
      scale_fill_manual(values = c(`FALSE` = "grey60", `TRUE` = "#d7301f"), guide = "none") +
      labs(x = if (input$metric == "n") "Crimes" else "Crimes per km²", y = NULL,
           title = "Top 15 school zones")
  })


  # ---- 311 Service Requests - Blaine Fielder ------------------------------

  filtered_calls <- reactive({
    d <- calls |>
      filter(
        call_date >= input$call_dates[1],
        call_date <= input$call_dates[2]
      )

    if (input$call_department != "All departments") {
      d <- d |>
        filter(Department == input$call_department)
    }

    d
  })


  # Summary of selected calls

  output$call_summary <- renderUI({
    d <- filtered_calls()

    avg_duration <- if (all(is.na(d$duration_Seconds))) {
      "N/A"
    } else {
      sprintf(
        "%.1f seconds",
        mean(d$duration_Seconds, na.rm = TRUE)
      )
    }

    HTML(sprintf(
      "<b>Total calls:</b> %s<br>
       <b>Average call duration:</b> %s",
      format(nrow(d), big.mark = ","),
      avg_duration
    ))
  })


  # Most common reasons for calling 311

  output$call_bar <- renderPlot({
    d <- filtered_calls() |>
      count(Called_About, sort = TRUE) |>
      slice_max(n, n = 10, with_ties = FALSE)

    ggplot(
      d,
      aes(
        x = n,
        y = fct_reorder(Called_About, n)
      )
    ) +
      geom_col(fill = "steelblue") +
      labs(
        x = "Number of calls",
        y = NULL,
        title = "Top 10 reasons for calling 311"
      ) +
      theme_minimal()
  })


  # Call volume over time

  output$call_trend <- renderPlot({
    d <- filtered_calls() |>
      mutate(
        month = as.Date(format(call_date, "%Y-%m-01"))
      ) |>
      count(month)

    ggplot(d, aes(x = month, y = n)) +
      geom_line(color = "steelblue", linewidth = 1) +
      geom_point(color = "steelblue") +
      scale_x_date(
        date_labels = "%b %Y",
        date_breaks = "1 month"
      ) +
      labs(
        x = NULL,
        y = "Number of calls",
        title = "311 call volume over time",
        caption = "September 2016 and April 2017 are partial months."
      ) +
      theme_minimal(base_size = 13)
  })


  # ---- Census & Demographics - Nardine -----------------------------------


  # Census map

  output$census_map <- renderLeaflet({

    metric <- input$census_metric
    req(metric)

    # Different color palettes for each demographic category

    palette_name <- switch(
      metric,
      school_age_pct = "Blues",
      median_income = "Greens",
      owner_occupied_pct = "Purples",
      below_200_pct = "Reds"
    )

    map_values <- census_map_data[[metric]]

    pal <- colorNumeric(
      palette = palette_name,
      domain = map_values,
      na.color = "transparent"
    )

    leaflet(census_map_data) |>
      addTiles(urlTemplate = carto_dark, attribution = carto_attr) |>
      addPolygons(
        fillColor = pal(map_values),
        fillOpacity = 0.8,
        color = "white",
        weight = 1,
        label = paste0(
          "Tract: ", census_map_data$GEOID,
          " | Value: ", round(map_values, 1)
        )
      ) |>
      addLegend(
        position = "bottomright",
        pal = pal,
        values = map_values,
        title = switch(
          metric,
          school_age_pct = "School-aged Population (%)",
          median_income = "Median Household Income ($)",
          owner_occupied_pct = "Owner-occupied Housing (%)",
          below_200_pct = "Below 200% Poverty (%)"
        )
      ) |>
      setView(
        lng = -86.25,
        lat = 41.68,
        zoom = 12
      )
  })


  # Census summary

  output$census_summary <- renderUI({

    req(input$census_metric)

    metric <- input$census_metric

    if (metric == "school_age_pct") {

      title <- "Average school-aged population"

      value <- paste0(
        round(mean(census_map_data$school_age_pct, na.rm = TRUE), 1),
        "%"
      )

    } else if (metric == "median_income") {

      title <- "Average tract median household income"

      value <- paste0(
        "$",
        format(
          round(mean(census_map_data$median_income, na.rm = TRUE)),
          big.mark = ","
        )
      )

    } else if (metric == "owner_occupied_pct") {

      title <- "Average owner-occupied housing"

      value <- paste0(
        round(mean(census_map_data$owner_occupied_pct, na.rm = TRUE), 1),
        "%"
      )

    } else {

      title <- "Average population below 200% of poverty threshold"

      value <- paste0(
        round(mean(census_map_data$below_200_pct, na.rm = TRUE), 1),
        "%"
      )
    }

    HTML(paste0(
      "<b>", title, "</b><br>",
      "<span style='font-size:22px;'>", value, "</span><br><br>",
      "Across ", nrow(census_map_data), " census tracts."
    ))
  })


  # Census chart: Top 10 tracts by school-aged population

  output$census_chart <- renderPlot({

    chart_data <- census_map_data |>
      st_drop_geometry() |>
      arrange(desc(school_age_pct)) |>
      slice_head(n = 10)

    ggplot(
      chart_data,
      aes(
        x = school_age_pct,
        y = fct_reorder(GEOID, school_age_pct)
      )
    ) +
      geom_col(fill = "steelblue") +
      labs(
        title = "Top 10 Census Tracts by School-Aged Population",
        x = "Population ages 5–17 (%)",
        y = "Census Tract"
      ) +
      theme_minimal(base_size = 13)
  })


  # ---- Street Lights ------------------------------------------------------

  output$lights_map <- renderLeaflet({
    leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
      addTiles(urlTemplate = carto_dark, attribution = carto_attr) |>
      setView(lng = -86.25, lat = 41.68, zoom = 13) |>
      addLegend(
        position = "bottomright",
        colors = c("#ffd54a", "#ff3b3b"),
        labels = c("Street light", "Crime"),
        opacity = 1
      )
  })

  lights_map_ready <- reactiveVal(FALSE)
  observeEvent(input$lights_map_zoom, lights_map_ready(TRUE), once = TRUE)

# soft lights that glow
  observe({
    req(lights_map_ready())
    proxy <- leafletProxy("lights_map") |> clearGroup("lights")
    if (isTRUE(input$show_lights)) {
      proxy |>
        addCircles(
          data = lights, lng = ~lon, lat = ~lat, group = "lights",
          radius = 30, stroke = FALSE,
          fillColor = "#ffd54a", fillOpacity = 0.18
        ) |>
        addCircleMarkers(
          data = lights, lng = ~lon, lat = ~lat, group = "lights",
          radius = 1.5, stroke = FALSE,
          fillColor = "#fff6c2", fillOpacity = 0.9
        )
    }
  })

# crimewave
  observe({
    req(lights_map_ready())
    proxy <- leafletProxy("lights_map") |> clearGroup("crimes")
    if (isTRUE(input$show_crimes)) {
      proxy |>
        addCircleMarkers(
          data = light_crimes, lng = ~lon, lat = ~lat, group = "crimes",
          radius = 2.5, stroke = FALSE,
          fillColor = "#ff3b3b", fillOpacity = 0.8
        )
    }
  })

}

shinyApp(ui = ui, server = server)