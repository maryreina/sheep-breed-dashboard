# code produces a UI where all sheep points show in the webmap. A second filter for country is added, the map dimensions are increased.
#A pop up is opened upon landing on the page with informatio and an "about this map button in the main panel".
#map is whole pane, with widgets on top

#need all data in pop-ups, title, more widgets, different basemap, finesse aesthetics
#need to learn how to publish to web and embed in a website



library(shiny)
library(leaflet)
library(shinydashboard)
library(htmltools)
library(mapview)
library(readr)
library(DT)
library(rsconnect)
library(tidyverse)
library(shinyWidgets)
library(shinyjs)


sheep <- readr::read_csv("data/testdata.csv")

# Data frame
df <- data.frame(
  Country = sheep$Country,
  Location = sheep$Location,
  Breed = sheep$Breed,
  lng = sheep$lng,
  lat = sheep$lat,
  Era = sheep$Era,
  Timeline = sheep$Timeline,
  Notes = sheep$Notes,
  Microns = sheep$Microns,
  Staple = sheep$Staple,
  Uses = sheep$Uses,
  Status = sheep$Status,
  Top20 = sheep$Top20,
  URL = sheep$URL,
  Merino = sheep$Merino,
  Tsigai = sheep$Tsigai
)

#-------------------------------------------------------------------
#Create UI

ui <- fluidPage(
  
  useShinyjs(),
  
  #CSS
  #widgets panel & tools
  
  
  tags$head(
    tags$style(HTML("
      html, body {
        width: 100%;
        height: 100%;
        margin: 0;
      }

      #map {
        height: 100vh !important;
      }


      .floating-panel {
        position: absolute;
        top: 10%;
        right: 80px;
        z-index: 1000;
        background-color: rgba(255,255,255,0.35);
        backdrop-filter: blur(8px);
        
        padding: 12px;
        border-radius: 6px;
        border: 1px solid rgba(255,255,255,0.4);
        
        box-shadow: 0 4px 12px rgba(0,0,0,0.2);
      }

/* Map title inside floating panel */

.map-title {
  font-size: 22px;
  font-weight: 700;
  color: #1F4E79;

  text-align: center;
  line-height: 1.3;

  margin-top: 0;
  margin-bottom: 18px;

  max-width: 280px;
}


  /* Breed information panel */

#breed_info_panel {

  position: absolute;

  top: 10%;
  left: 5%;

  width: 550px;
  max-width: 90vw;
  max-height: 85vh;

  box-sizing: border-box;

  overflow-y: auto;
  overflow-x: hidden;

  background-color: white;

  padding: 20px;

  border-radius: 10px 0 0 10px;

  box-shadow: -4px 0 15px rgba(0,0,0,0.25);

  z-index: 10000;
}

/* Make the breed table fit the panel */

#breed_info_panel .dataTables_wrapper {
  width: 100%;
  max-width: 100%;
}

/* Make breed photographs responsive */

#breed_info_panel img {
  max-width: 100%;
  height: auto;
  object-fit: contain;
}

/* Mobile and smaller screens */

@media (max-width: 768px) {

  #breed_info_panel {

    top: 5%;
    left: 5%;

    width: 95vw;
    max-width: 95vw;

    max-height: 90vh;

    padding: 12px;

    border-radius: 8px;
  }

  .floating-panel {

    top: 10px;
    left: 5%;

    max-width: 75vw;
  }

}

.era-panel summary {
  cursor: pointer;
  font-weight: bold;
  padding: 6px;
  border-radius: 4px;
  border: 1px solid rgba(255,255,255,0.4);
  background-color: rgba(255,255,255,0.2);
}

.era-panel[open] summary {
  margin-bottom: 10px;
}

    "))
  ),
  
  div(
    class = "floating-panel",
    
    # Map title
    tags$h3(
      "The origins of wool-producing sheep breeds",
      class = "map-title"
    ),
    
    actionButton(
      "micron_help",
      label = "Click for info on micron & staple",
      icon = icon("circle-question"),
      style = "
    background: transparent;
    border: none;
    padding: 20px;
  "),
    
    selectInput(
      "Country",
      "Filter map by country of origin:",
      choices = sort(unique(df$Country)),
      multiple = TRUE),
    
    selectInput(
      "SheepBreed",
      "Filter map by sheep breed:",
      choices = sort(unique(df$Breed)),
      multiple = TRUE),
    
    prettySwitch(
      inputId = "show_yes_only",
      label = "Top 20 breeds used for most knitting yarn",
      value = FALSE,
      fill = TRUE,
      status = "success"),
    
    prettySwitch(
      inputId = "show_1_only",
      label = "Breeds derived from Merino",
      value = FALSE,
      fill = TRUE,
      status = "success"),
    
    tags$details(
      class = "era-panel",
      
      tags$summary("Click to explore how old breeds are:"),
      
      checkboxGroupInput(
        "era_filter",
        label = "Select to see sheep breeds dating from the:",
        choices = c(
          "Neolitic, Bronze, or Iron Age",
          "Medieval Period",
          "Early Modern Era",
          "18th century",
          "19th century",
          "20th century",
          "21st century",
          "Unknown")),
      style = "
    background: transparent;
    border: none;
    padding: 0px;
    "),
    
    
  ),
  
  #Breed info panel that pops up
  div(
    id = "breed_info_panel",
    class = "attribute-panel",
    style = "
    display: none;
    position: fixed;
    top: 10%;
    right: 0px;
    width: 550px;
    max-width: 90vw;
    max-height: 85vh;
    overflow-y: auto;
    background-color: white;
    padding: 20px;
    border-radius: 10px;
    box-shadow: 0 4px 15px rgba(0,0,0,0.25);
    z-index: 10000;
    color: #1F4E79;
  ",
    
    div(
      style = "
      display:flex;
      justify-content:space-between;
      align-items:center;
      margin-bottom:8px;
    ",
      
      tags$strong("Breed Information"),
      
      actionButton(
        "close_table",
        label = NULL,
        icon = icon("xmark"),
        style = "
        background:none;
        border:none;
        font-size:16px;
        padding:0;
        color:#444;
      ")),
    
    uiOutput("breed_image"),
    
    DTOutput("breed_table")
  ),
  
  leafletOutput("map")
)

#---------------------------------------------------------------------
#Server

server <- function(input, output, session) {
  
  output$breed_table <- renderDT({
    
    req(input$map_marker_click)
    
    selected_breed <- input$map_marker_click$id
    
    selected_record <- df[df$Breed == selected_breed, ]
    
    attrib_table <- data.frame(
      
      Field = c(
        "Breed",
        "Country",
        "Location",
        "Timeline",
        "Notes",
        "Uses",
        "Wool Microns",
        "Wool Staple"),
      
      Value = c(
        selected_record$Breed[1],
        selected_record$Country[1],
        selected_record$Location[1],
        selected_record$Timeline[1],
        selected_record$Notes[1],
        selected_record$Uses[1],
        selected_record$Microns[1],
        selected_record$Staple[1]))
    
    datatable(
      attrib_table,
      rownames = FALSE,
      selection = "none",
      options = list(
        dom = 't',
        paging = FALSE,
        ordering = FALSE,
        searching = FALSE,
        info = FALSE))
    
  })
  
  output$breed_image <- renderUI({
    
    req(input$map_marker_click)
    
    selected_breed <- input$map_marker_click$id
    
    selected_record <- df[df$Breed == selected_breed, ]
    
    if (
      is.na(selected_record$URL[1]) ||
      selected_record$URL[1] == ""
    ) {
      return(NULL)
    }
    
    tags$img(
      src = selected_record$URL[1],
      style = "
      width:100%;
      max-width:450px;
      height:auto;
      border-radius:6px;
      margin-bottom:10px;
      display:block;
      margin-left:auto;
      margin-right:auto;
    "
    )
    
  })  
  
  observeEvent(input$map_marker_click, {
    shinyjs::show("breed_info_panel")})
  observeEvent(input$close_table, {shinyjs::hide("breed_info_panel")})
  
  
  #initial pop-up  
  showModal(
    modalDialog(
      title = "About this Map",
      
      p("This map shows the geographic origins of the world's wool-producing sheep breeds. Hit each point for individual breed information, or use the tools (right-hand) to filter the data."),
      p("Breed types were derived from the UN's 'Domestic Animal Diversity Information System' (DAD-IS). Qualitative information and photos were sourced widely from the web."),
      p("Get in touch if you find mistakes, omissions, or have questions."),
      
      easyClose = TRUE,
      footer = tagList(
        modalButton("Close"))))
  
  
  #reactive data subset  
  filtered_data <- reactive({
    
    data <- df
    
    # Filter breeds only if at least one breed is selected
    if (!is.null(input$SheepBreed) && length(input$SheepBreed) > 0) {
      data <- data[data$Breed %in% input$SheepBreed, ]}
    
    # Filter countries only if at least one country is selected
    if (!is.null(input$Country) && length(input$Country) > 0) {
      data <- data[data$Country %in% input$Country, ]}
    
    if (input$show_yes_only) {
      data <- data[data$Top20 == "Yes", ]}
    
    if (input$show_1_only) {
      data <- data[data$Merino == "Yes", ]}
    
    if (!is.null(input$era_filter) &&
        length(input$era_filter) > 0) {
      data <- data[data$Era %in% input$era_filter, ]}
    
    data
  })
  
  observe({
    
    map_data <- filtered_data()
    
    # Only zoom if matching records exist
    req(nrow(map_data) > 0)
    
    # Remove records with missing coordinates
    map_data <- map_data[
      !is.na(map_data$lng) &
        !is.na(map_data$lat),
    ]
    
    req(nrow(map_data) > 0)
    
    leafletProxy("map") %>%
      fitBounds(
        lng1 = min(map_data$lng),
        lat1 = min(map_data$lat),
        lng2 = max(map_data$lng),
        lat2 = max(map_data$lat),
        options = list(maxZoom = 7)
      )
    
  })
  
  observeEvent(input$micron_help, {
    
    showModal(
      modalDialog(
        
        title = "Understanding micron and staple",
        
        
        p(
          "Wool micron measures the diameter of a wool fibre. Staple refers to the length of a cluster of wool fibres. 
          The shorter the staple, generally the finer the wool. Lower micron values indicate finer, softer wool. Micron 
          is one of the most important measures of wool quality and suitability for different uses.:"
        ),
        
        p(
          "Microns:"
        ),
        tags$ul(
          
          tags$li("<18 μm: Ultra-fine wool"),
          tags$li("18-24 μm: Fine apparel wool"),
          tags$li("25-30 μm: Medium wool"),
          tags$li(">30 μm: Coarse wool")
          
        ),
        
        p(
          "Staple:"
        ),
        tags$ul(
          tags$li("<5 cm: finer, softer wools"),
          tags$li(">10 cm: longer, lustrous wools")
          
        ),
        
        easyClose = TRUE,
        footer = modalButton("Close")))
  })
  
  
  #map  
  output$map <- renderLeaflet({
    map_data <- filtered_data()
    
    leaflet() %>%
             addProviderTiles(providers$Esri.WorldStreetMap) %>%
      #addTiles(
      #  urlTemplate = "https://basemaps.cartocdn.com/rastertiles/voyager/{z}/{x}/{y}.png?key=CARTO_API_KEY",
      #  attribution = "© OpenStreetMap contributors © CARTO"
      #) %>%
      addCircleMarkers(
        data = map_data,
        ~lng,
        ~lat,
        layerId = ~Breed,
        color = "red",
        opacity = 1,
        fillColor = "blue",
        fillOpacity = 1,
        radius = 2)})
}



shinyApp(ui, server)

