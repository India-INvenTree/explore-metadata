#    http://shiny.rstudio.com/
library(shiny)
library(tidyverse)
library(leaflet)
library(sp)
library(sf)
library(curl)
library(data.table)
library(readr)
library(RCurl)
library(shinyWidgets)
library(plotly)


INvenTree_data_fin <- read.csv("https://raw.github.com/India-INvenTree/metadataset/master/INvenTree_data.csv")
INvenTree_data_fin$tot_area <- INvenTree_data_fin$tot_area *100

# Loading india map
# India_shp <- read_sf("Inventree_trial/Maps/in_shp 2/in.shp")
# Get from git

# Define UI for application that draws a histogram

# USER INTERFACE
ui <- fluidPage(
        # Show a map
    sidebarLayout(
      sidebarPanel(
        
        # Input for study area
        numericRangeInput("PlotSize",
                    "Total study area (ha)",
                    min = 0.0005,
                    max = 850,
                    value = c(0.0005, 850), step = 0.0005),
        tags$p("min = 0.0005 ha, max = 850 ha"),
        
        # Input for publication year
        numericRangeInput("Year",
                    "Publication year",
                    min = 1991,
                    max = 2023,
                    value = c(1991, 2023)),
        tags$p("min = 1991, max = 2023"),
        
        # Input for biome - need to change to multiple select
        selectInput("Biome",'Biome', 
                    choices = c("All Biomes", sort(unique(INvenTree_data_fin$BIOME_NAME)))),
        
        # Input for survey type - need to change to multiple select
        selectInput("Survey",'Survey type', 
                    choices = c("All plots", sort(unique(INvenTree_data_fin$survey))))
      ),
      
      # Generated Plot, table and download button
      mainPanel(
        tabsetPanel(
          id = 'page',
          tabPanel("Exploring INvenTree",
                   plotlyOutput("IndiaMap"),
                   DT::DTOutput("SummaryTable")),
          tabPanel("Download data",
                   downloadButton("downloadData", "Download Inventree Data"))
        )
        
      )
    )
)

# SERVER
server <- function(input, output) {
  
  # Creating the output data set for the plot
  output$IndiaMap <- renderPlotly({
    inventree_dat_fil <- INvenTree_data_fin %>% 
      filter(area_keep ==1) %>%
      filter(tot_area >= input$PlotSize[1] & tot_area <= input$PlotSize[2]) # filtering to data within selected area bound
    inventree_dat_fil <- inventree_dat_fil %>% 
      filter(Pub_Year >= input$Year[1] & Pub_Year <= input$Year[2])  # data filtering to data within selected year bound
    # Filtering biome selection
    if(input$Biome != "All Biomes"){
      inventree_dat_fil <- inventree_dat_fil %>% 
        filter(biome_keep ==1) %>% 
        filter(BIOME_NAME == input$Biome)
    }
    # Filtering survey type selection
    if(input$Survey != "All plots"){
      inventree_dat_fil <- inventree_dat_fil %>% filter(survey == input$Survey)
    }
  
    # Making the plot
    India_plot <- ggplot(India_shp[2])+
      geom_sf(fill = "white")+
      theme_bw()+
      geom_point(data = inventree_dat_fil, 
                 aes(y = latitude_site_decimal,
                     x = longitude_site_decimal,
                     size = tot_area),
                 colour = "blue",  alpha = 0.2)+
      labs(y = "", x= "", size = "Total area (ha)") 
    
    # Adding the hover text
    India_plot <- India_plot %>% 
      add_trace(labels = c("R", "Python", "Java Script", "Matlab"),
                             text = c("textA", "TextB", "TextC", "TextD"),
                             hoverinfo = 'y')
    India_plot
  })
  
  # Same code as above for the summary table - need to see if both can be done together without repeating code
  output$SummaryTable <- DT::renderDT({
    inventree_dat_fil <- INvenTree_data_fin %>% filter(tot_area >= input$PlotSize[1] & tot_area <= input$PlotSize[2]) # adding an upper limit
    inventree_dat_fil <- INvenTree_data_fin %>% filter(Pub_Year >= input$Year[1] & Pub_Year <= input$Year[2]) # adding an upper limit
    if(input$Biome != "All Biomes"){
      inventree_dat_fil <- inventree_dat_fil %>% filter(biome_keep ==1) %>% filter(BIOME_NAME == input$Biome)
    }
    if(input$Survey != "All plots"){
      inventree_dat_fil <- inventree_dat_fil %>% filter(survey == input$Survey)
    }
    
    # Creating the summary table
    SummaryTable <- inventree_dat_fil %>% 
      filter(tot_area >= input$PlotSize) %>% 
      select(Article.Title, Authors, Pub_Year, Source.Title, DOI) %>% 
      rename(Title = Article.Title,
             Year = Pub_Year,
             Journal = Source.Title) 
    DT::datatable(SummaryTable)
    
  })

  # downloading data
  output$downloadData <- downloadHandler({
    filename = function() {paste("Inventree_Dat_", Sys.Date(), ".csv", sep = "")}
    content = function(fname) {
      
    # same code as above for the download button
      inventree_dat_fil <- INvenTree_data_fin %>% 
        filter(area_keep ==1) %>% 
        filter(tot_area >= input$PlotSize[1] & tot_area <= input$PlotSize[2])
      inventree_dat_fil <- inventree_dat_fil %>% filter(Pub_Year >= input$Year[1] & Pub_Year <= input$Year[2])
      if(input$Biome != "All Biomes"){
        inventree_dat_fil <- inventree_dat_fil %>% 
          filter(biome_keep ==1) %>% 
          filter(BIOME_NAME == input$Biome)}
      if(input$Survey != "All plots"){
        inventree_dat_fil <- inventree_dat_fil %>% 
          filter(survey == input$Survey)}
      
      # writing it as csv
      write.csv(inventree_dat_fil, file = fname)
      }
  }
  )
}

# Run the application 
shinyApp(ui = ui, server = server)

