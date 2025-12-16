library(shiny)
library(tidyverse)
library(sf)
library(scales)
library(rnaturalearth)

# ---------------------------
# 1. Load data
# ---------------------------

volcano <- read_csv("volcano_kyushu.csv", show_col_types = FALSE)
onsen   <- read_csv("onsen_kyushu.csv", show_col_types = FALSE)
tourism <- read_csv("Tourism_recent_decade_clean.csv", show_col_types = FALSE)
visit   <- read_csv("visit_rate_clean.csv", show_col_types = FALSE)

# ---------------------------
# 2. Mapping
# ---------------------------

japan_sf <- ne_states(country = "japan", returnclass = "sf")

kyushu_sf <- japan_sf %>%
  filter(name %in% c(
    "Fukuoka", "Saga", "Nagasaki",
    "Kumamoto", "Oita", "Miyazaki", "Kagoshima"
  ))

volcano_sf <- volcano %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326)

onsen_sf <- onsen %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326)

# 30km buffer
volcano_buf <- volcano_sf %>%
  st_transform(3857) %>%
  st_buffer(30000) %>%
  st_transform(4326)

# ---------------------------
# 3. UI
# ---------------------------

ui <- fluidPage(
  titlePanel("Mapping Volcano, Onsen and Tourism in Kyushu"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Tourism region selection"),
      selectInput(
        "region_pick",
        "Select region(s):",
        choices = sort(unique(tourism$region)),
        selected = "Kyushu",
        multiple = TRUE
      )
    ),
    
    mainPanel(
      tabsetPanel(
        
        tabPanel(
          "Locatioin of Volcano (Kyushu)",
          plotOutput("map_volcano", height = 600)
        ),
        
        tabPanel(
          "Location of Volcano and Onsen",
          plotOutput("map_onsen", height = 600)
        ),
        
        tabPanel(
          "Tourism Time Trend",
          plotOutput("tourism_plot", height = 600)
        )
      )
    )
  )
)

# ---------------------------
# 4. Server
# ---------------------------

server <- function(input, output, session) {
  
  # -------- tab 1 --------
  output$map_volcano <- renderPlot({
    ggplot() +
      geom_sf(data = kyushu_sf,
              fill = "grey85",
              color = "black",
              linewidth = 0.4) +
      geom_sf(data = volcano_sf,
              color = "red",
              alpha = 0.6) +
      labs(
        title = "Active Volcanoes in Kyushu - Japan",
        subtitle = "Locations based on JMA data"
      ) +
      coord_sf() +
      theme_minimal()
  })
  
  # -------- tab 2 --------
  output$map_onsen <- renderPlot({
    ggplot() +
      geom_sf(data = kyushu_sf,
              fill = "grey85",
              color = "black",
              linewidth = 0.4) +
      geom_sf(data = volcano_buf,
              fill = "red",
              color = NA,
              alpha = 0.3) +
      geom_sf(data = volcano_sf,
              color = "red",
              size = 2) +
      geom_sf(data = onsen_sf,
              aes(color = heating_type),
              size = 0.8,
              alpha = 0.7) +
      scale_color_manual(
        values = c(
          "Hot-water" = "#1f78b4",
          "Steam-heated" = "#33a02c"
        ),
        name = "Onsen type"
      ) +
      labs(
        title = "Spatial Distribution of Volcanoes and Onsen",
        subtitle = "Hot-water and steam-heated onsen",
        caption = "Red areas indicate 30 km region around active volcanoes"
      ) +
      theme_minimal()
  })
  
  # -------- tab 3 --------
  output$tourism_plot <- renderPlot({
    
    req(input$region_pick)
    
    tourism %>%
      filter(region %in% input$region_pick) %>%
      ggplot(aes(
        x = year,
        y = value,
        color = region,
        group = region
      )) +
      geom_line(linewidth = 1) +
      geom_point() +
      scale_y_continuous(labels = comma) +
      scale_x_continuous(breaks = seq(2011, 2024, 1)) +
      labs(
        title = "Tourism Trend by Region",
        subtitle = "Japan (2011–2024)",
        x = "Year",
        y = "Number of Guests",
        color = "Region"
      ) +
      theme_minimal()
  })
  

}

shinyApp(ui, server)
