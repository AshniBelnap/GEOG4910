#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#


library(tidyverse)
library(terra)
library(raster)
library(shiny)
library(leaflet)
library(DT)
library(sf)
library(scales)  
library(leaflet.extras) 
library(bslib)


lmop2 <- read.csv("lmopdataut2.csv")
lmop_NA2 <- subset(lmop2, !is.na(lmop2$Latitude))  
lmopshp2 <- st_as_sf(lmop_NA2, coords = c("Longitude", "Latitude"), crs = st_crs(4326))
counties <- st_read("Counties.shp")
lmop_crs2 <- st_transform(lmopshp2, crs(counties))
crs <- st_crs(32612)
cty_crs <- st_transform(counties, crs)

data <- st_transform(lmop_crs2, crs = 4326)
map <- st_transform(cty_crs, crs = 4326)


pal <- colorFactor(palette = "Dark2", domain = lmop_crs2$Categories)

# UI definition
ui <- fluidPage(
  titlePanel("Utah Landfill Gas Capture System Explorer"),
  sidebarLayout(
    sidebarPanel(
      selectInput(inputId = "landfillselected",
                  label = "Landfill Selected:",
                  choices = unique(data$Landfill.Name),
                  selected = unique(data$Landfill.Name)[1])),
    mainPanel(
      leafletOutput(outputId = "map_data"),
      DTOutput("table")
    )
  ),
  theme = bs_theme(preset = "united")
)

# Server logic
server <- function(input, output, session) {
  
  showPopup <- function(lng, lat, content) {
    leafletProxy("map_data") %>%
      addPopups(lng, lat, content, layerId = "selectedLandfillPopup")
  }
  
  mydata <- reactive({
    if (is.null(input$landfillselected)) {
      df <- data
    } else {
      df <- data[data$Landfill.Name %in% input$landfillselected, ]
    }
    df
  })
  
  output$table <- DT::renderDataTable(
    datatable(mydata())
  )
  
  output$map_data <- renderLeaflet({
    leaflet(options = leafletOptions(minZoom = 6, maxZoom = 12)) %>%
      setView(lng = -112, lat = 39.5, zoom = 6) %>%
      addProviderTiles(providers$Esri.WorldStreetMap) %>%
      addPolygons(data = map,
                  fillColor = "grey93",
                  color = "grey",
                  weight = 2) %>%
      addCircleMarkers(data = data,
                       fillColor = ~pal(Categories),
                       color = NA,
                       radius = ~Landfill.Waste..millions.of.tons. + 5,
                       fillOpacity = 1,
                       popup = ~paste("", Landfill.Name, "<br>",
                                      "Status:", Categories, "<br>",
                                      "Landfill Waste: ", Landfill.Waste..millions.of.tons., " million tons"), 
                       layerId = ~Landfill.Name)
  })
  
  observeEvent(input$landfillselected, {
    req(input$landfillselected)
    
    selected_point <- data[data$Landfill.Name == input$landfillselected, ]
    
    if (nrow(selected_point) > 0) {
      coords <- st_coordinates(selected_point)
      lng <- coords[1]
      lat <- coords[2]
      
      leafletProxy("map_data") %>%
        clearPopups() %>% 
        setView(lng = lng, lat = lat, zoom = 10) %>%
        addPopups(
          lng = lng,
          lat = lat,
          popup = paste0("<strong>", selected_point$Landfill.Name, "</strong><br>",
                         "Status: ", selected_point$Categories, "<br>",
                         "Landfill Waste: ", selected_point$Landfill.Waste..millions.of.tons., " million tons"),
          layerId = "selectedLandfillPopup"
        )
    }
  })
}

# Run the application
shinyApp(ui = ui, server = server)
