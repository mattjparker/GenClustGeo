##Loading required packages###
library(tidyverse)
library(RColorBrewer)
library(spdep)
library(shiny)
library(sf)
library(leaflet)

##Loading the dataset and clustering##
load("glasgow.data.RData")
load("kc.RData")
load("clusters.RData")

#Changing the coordinate reference system#
glasgow.data <- st_transform(glasgow.data, crs = "EPSG:4326") #Changing data to long-lat

################################################################################
#############Creating the shiny app#############################################
################################################################################

##User interface##

ui <- fluidPage(
  
  # Title
  titlePanel(
    "Map of spatial clusters of self reported poor health across Glasgow"
  ),
  
  sidebarLayout(
    
    # Sidebar
    sidebarPanel(
      
      h3("Controls"),
      
      sliderInput(
        inputId = "alpha",
        label = "Value of α",
        min = 0,
        max = 1,
        value = 0,
        step = 0.1,
        animate = animationOptions(
          interval = 1500,
          loop = FALSE,
          playButton = "▶",
          pauseButton = "⏸"
        )
      ),
      
      # Radio button
      
      radioButtons( 
        inputId = "radio", 
        label = "Algorithm", 
        choices = list("ClustGeo", "GenClustGeo") 
      ), 
      
      hr(),
      textOutput("no_of_clusters"),
    ),
    
    # Main panel (map)
    mainPanel(
      leafletOutput("map", height = "90vh")
    )
  )
)

##Server elements##
server <- function(input, output){
  
  ###Set_up###
  
  alpha_values <- seq(0,1,0.1)
  algorithms <- c("ClustGeo","GenClustGeo")
  
  
  #Value of alpha currently at on the slider#
  current_alpha = reactive({
    input$alpha
  })
  
  #Index for the current value of alpha#
  current_index = reactive({
    which(near(alpha_values, input$alpha))
  })
 
  #Obtaining the current algorithm#
  current_algorithm = reactive({
    which(input$radio==algorithms)
  }) 
 
  #Current number of spatially contiguous clusters#
  current_nc <- reactive({
    kc[current_algorithm(),current_index()]
  })
  
  
  #Output for the number of contiguous clusters# 
  output$no_of_clusters <- renderText({
    paste("Number of spatially contiguous clusters:", current_nc())
  })
  
  ###Plot####
  colours.plot <- colorNumeric(palette = "YlOrRd", glasgow.data$SPR.BVB, reverse = FALSE)
  
  #Geometry boundary df#
  geometries_df <- reactive({ glasgow.data %>% 
    group_by(clusters[[current_algorithm()]][,current_index()]) %>%
    summarise() %>%
    st_boundary()
  })
  
  
  #Leaflet map output (normal without reactive elements)#
  output$map = renderLeaflet({
    leaflet()  %>%  
      addTiles()  %>% 
      addPolygons(data = glasgow.data, fillColor = ~colours.plot(glasgow.data$SPR.BVB), color = "grey", weight = 1, fillOpacity = 0.6) %>%
      addLegend(pal = colours.plot, values = glasgow.data$SPR.BVB, opacity = 1, title = "SPR") %>%
      addScaleBar(position = "bottomleft")
  })
  
  #Adding the boundary lines#
  observeEvent({current_alpha() 
    current_algorithm()},
    {
    leafletProxy("map") %>%
      clearGroup("clusters") %>%
      addPolylines(data = geometries_df(), color = "slateblue", weight = 4, dashArray = "10,5", 
                   fillOpacity = 0.9, group = "clusters")
  })
}
##Running the app##
shinyApp(ui, server)


