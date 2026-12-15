
library(shiny)
library(tidyverse)
library(sf)
library(leaflet)


# 1. LOAD THE DATA  (files live in the "data" folder)

### create connection point. don't forget to copy token
rsconnect::setAccountInfo(name='jca1842',
                          token='5C2AF0A1BE4BB8624486EF9294CA969D',
                          secret='+HTcF0y7Np0d0Pgh5FwYwU3SdFUB6YPHxY78se9l')


# --- Abandoned properties (Blkight)

abandoned <- st_read("data/Abandoned_Property_Parcels/Abandoned_Property_Parcels.shp")

# Group outcomes---- three simple categories
abandoned <- abandoned %>%
  mutate(Outcome = case_when(
    Outcome_St %in% c("Demolished", "Deconstructed")      ~ "Demolished",
    Outcome_St %in% c("Repaired", "Repaired & Occupied")  ~ "Repaired",
    TRUE                                                  ~ "Unresolved"),
  District = ifelse(is.na(Council_Di), "Unknown", paste("District", Council_Di)),
  Address  = paste(Address_Nu, Street_Nam, Suffix))

#####
# turn each into one point so we can map circles
abandoned_pts <- st_centroid(abandoned)

# --- Police incidents (csv)
crime <- read_csv("data/SB_PoliceData.csv") %>%
  distinct() %>%                                   
  filter(lat > 41.5, lat < 41.8, lon > -86.4, lon < -86.1) %>%  # something was wrong >> removd bad coordinates
  mutate(date  = as.Date(date),
         year  = year(date),
         month = floor_date(date, "month"))

# --- 311 calls (csv)
calls <- read_csv("data/311_Phone_Call_Log_Mod.csv") %>%
  mutate(Call_Date = with_tz(ymd_hms(Call_Date), "America/Indiana/Indianapolis"),
         Hour      = hour(Call_Date),
         Day       = wday(Call_Date, label = TRUE),
         Minutes   = duration_Seconds / 60)

departments <- calls %>% count(Department, sort = TRUE) %>% pull(Department)

# --- Parks (csv) ----------------------------------------------------------
parks <- read_csv("data/Parks_Locations_and_Features.csv") %>%
  filter(!is.na(Lat))

# The amenity columns are everything between Zip_Code and Address
amenities <- parks %>% select(Zip_Code:Address) %>% select(-Zip_Code, -Address) %>% names()
parks <- parks %>%
  mutate(across(all_of(amenities), ~ replace_na(.x, 0)),
         Num_Amenities = rowSums(across(all_of(amenities)) > 0))

# --- Combine crime + abandoned properties on a grid ----------------------
# Make a grid of squares over the city
# count how many crimes and abandoned parcels fall in each square.
crime_pts <- st_as_sf(crime, coords = c("lon", "lat"), crs = 4326)
grid <- st_make_grid(crime_pts, cellsize = 0.008) %>% st_sf()
grid$Crimes    <- lengths(st_intersects(grid, crime_pts))
grid$Abandoned <- lengths(st_intersects(grid, abandoned_pts))
grid <- grid %>% filter(Crimes > 0 | Abandoned > 0)

grid <- grid %>%
  mutate(Abandoned_Group = cut(Abandoned, breaks = c(-1, 0, 5, 20, Inf),
                               labels = c("None", "1-5", "6-20", "21+")))


# 2. COLOR PALETTES

### general 
outcome_pal <- colorFactor(palette = c("darkorange", "seagreen", "royalblue"),
                           domain = c("Demolished", "Repaired", "Unresolved"))


# 3. USER INTERFACE

ui <- navbarPage("South Bend Neighborhood Dashboard",

  # ---------------- TAB 1: Crime + Abandoned (team lead) ----------------
  tabPanel("Overview: Crime & Abandoned Properties",
    sidebarLayout(
      sidebarPanel(
        selectInput(inputId = "grid_var", label = "Color the map by",
                    choices = c("Crimes", "Abandoned")),
        p("Each square is about half a mile across."),
        p("Areas with more abandoned properties also tend to have more crime.")
      ),
      mainPanel(
        leafletOutput(outputId = "grid_map"),
        plotOutput(outputId = "grid_bar")
      )
    )
  ),

  # ---------------- TAB 2: Abandoned properties (member 1) --------------
  tabPanel("Abandoned Properties",
    sidebarLayout(
      sidebarPanel(
        checkboxGroupInput(inputId = "outcome", label = "Outcome",
                           choices = c("Demolished", "Repaired", "Unresolved"),
                           selected = c("Demolished", "Repaired", "Unresolved")),
        selectInput(inputId = "district", label = "Council district",
                    choices = c("All", sort(unique(abandoned$District))), selected = "All")
      ),
      mainPanel(
        leafletOutput(outputId = "abandoned_map"),
        plotOutput(outputId = "abandoned_bar")
      )
    )
  ),

  # ---------------- TAB 3: Crime (member 2) -----------------------------
  tabPanel("Crime",
    sidebarLayout(
      sidebarPanel(
        sliderInput(inputId = "years", label = "Years",
                    min = min(crime$year), max = max(crime$year),
                    value = c(min(crime$year), max(crime$year)), sep = "")
      ),
      mainPanel(
        leafletOutput(outputId = "crime_map"),
        plotOutput(outputId = "crime_line")
      )
    )
  ),

  # ---------------- TAB 4: 311 calls (member 3) -------------------------
  tabPanel("311 Calls",
    sidebarLayout(
      sidebarPanel(
        selectInput(inputId = "dept", label = "Department",
                    choices = c("All", departments), selected = "All")
      ),
      mainPanel(
        tabsetPanel(
          tabPanel("Top reasons", plotOutput(outputId = "calls_reasons")),
          tabPanel("Time of day", plotOutput(outputId = "calls_hour"))
        )
      )
    )
  ),

  # ---------------- TAB 5: Parks (member 4) -----------------------------
  tabPanel("Parks",
    sidebarLayout(
      sidebarPanel(
        selectInput(inputId = "park_type", label = "Park type",
                    choices = c("All", sort(unique(parks$Park_Type))), selected = "All"),
        selectInput(inputId = "amenity", label = "Must have this amenity",
                    choices = c("Any", amenities), selected = "Any")
      ),
      mainPanel(
        leafletOutput(outputId = "parks_map"),
        tableOutput(outputId = "parks_table")
      )
    )
  )
)

# =====================================================================
# 4. SERVER

### make mult tabs here
server <- function(input, output) {

  # ---------------- TAB 1: Crime + Abandoned ----------------------------
  output$grid_map <- renderLeaflet({
    values <- grid[[input$grid_var]]
    grid_pal <- colorNumeric(palette = "Blues", domain = values)
    leaflet() %>%
      addTiles() %>%
      addPolygons(data = grid, fillColor = grid_pal(values), fillOpacity = 0.7,
                  color = "white", weight = 1,
                  popup = paste("Crimes:", grid$Crimes, "<br>Abandoned parcels:", grid$Abandoned)) %>%
      addLegend(pal = grid_pal, values = values, title = input$grid_var)
  })

  output$grid_bar <- renderPlot({
    grid %>%
      st_drop_geometry() %>%
      group_by(Abandoned_Group) %>%
      summarise(Avg_Crimes = mean(Crimes)) %>%
      ggplot(aes(x = Abandoned_Group, y = Avg_Crimes)) +
      geom_col(fill = "steelblue") +
      labs(title = "Average crimes per area, by number of abandoned properties",
           x = "Abandoned properties in the area", y = "Average crimes") +
      theme_minimal(base_size = 14)
  })

# TAB 2: Abandoned properties
  abandoned_active <- reactive({
    d <- abandoned_pts %>% filter(Outcome %in% input$outcome)
    if (input$district != "All") {
      d <- d %>% filter(District == input$district)
    }
    d
  })

  output$abandoned_map <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      addCircleMarkers(data = abandoned_active(), radius = 4, stroke = FALSE, fillOpacity = 0.8,
                       color = ~outcome_pal(Outcome),
                       popup = ~paste(Address, "<br>", Outcome, "<br>", District)) %>%
      addLegend(pal = outcome_pal, values = c("Demolished", "Repaired", "Unresolved"),
                title = "Outcome")
  })

  output$abandoned_bar <- renderPlot({
    abandoned_active() %>%
      st_drop_geometry() %>%
      count(District, Outcome) %>%
      ggplot(aes(x = District, y = n, fill = Outcome)) +
      geom_col() +
      scale_fill_manual(values = c(Demolished = "darkorange", Repaired = "seagreen",
                                   Unresolved = "royalblue")) +
      labs(title = "Abandoned properties by council district", x = NULL, y = "Properties") +
      theme_minimal(base_size = 14)
  })

  # TAB 3: Crime
  crime_active <- reactive({
    crime %>% filter(year >= input$years[1], year <= input$years[2])
  })

  output$crime_map <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      addCircleMarkers(data = crime_active(), lng = ~lon, lat = ~lat, radius = 3,
                       popup = ~paste(street, "<br>", date),
                       clusterOptions = markerClusterOptions())
  })

  output$crime_line <- renderPlot({
    crime_active() %>%
      count(month) %>%
      ggplot(aes(x = month, y = n)) +
      geom_line(color = "steelblue", linewidth = 1) +
      geom_smooth(se = FALSE, color = "black") +
      labs(title = "Crimes per month", x = NULL, y = "Crimes") +
      theme_minimal(base_size = 14)
  })

  # TAB 4: 311 calls 
  calls_active <- reactive({
    if (input$dept == "All") {
      calls
    } else {
      calls %>% filter(Department == input$dept)
    }
  })

  output$calls_reasons <- renderPlot({
    calls_active() %>%
      count(Called_About, sort = TRUE) %>%
      head(10) %>%
      ggplot(aes(x = reorder(Called_About, n), y = n)) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      labs(title = "Top 10 reasons residents called 311", x = NULL, y = "Calls") +
      theme_minimal(base_size = 14)
  })

  output$calls_hour <- renderPlot({
    calls_active() %>%
      count(Day, Hour) %>%
      ggplot(aes(x = Hour, y = Day, fill = n)) +
      geom_tile(color = "white") +
      scale_fill_gradient(low = "white", high = "steelblue") +
      labs(title = "When residents call 311", x = "Hour of day", y = NULL, fill = "Calls") +
      theme_minimal(base_size = 14)
  })

  # ---------------- TAB 5: Parks ----------------------------------------
  parks_active <- reactive({
    d <- parks
    if (input$park_type != "All") {
      d <- d %>% filter(Park_Type == input$park_type)
    }
    if (input$amenity != "Any") {
      d <- d %>% filter(.data[[input$amenity]] > 0)
    }
    d
  })

  output$parks_map <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      addCircleMarkers(data = parks_active(), lng = ~Lon, lat = ~Lat, radius = 7,
                       color = "seagreen", fillOpacity = 0.8,
                       popup = ~paste(Park_Name, "<br>", Park_Type))
  })

  output$parks_table <- renderTable({
    parks_active() %>%
      select(Park_Name, Park_Type, Num_Amenities, Address) %>%
      arrange(desc(Num_Amenities))
  })
}

# Run the application
shinyApp(ui = ui, server = server)


