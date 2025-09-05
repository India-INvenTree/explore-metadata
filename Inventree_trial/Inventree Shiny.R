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
#x <- getURL('https://github.com/India-INvenTree/metadataset/blob/main/INvenTree_data.csv')
#dat_git <-read.csv(url("https://github.com/India-INvenTree/metadataset/blob/main/INvenTree_data.csv"))

INvenTree_data_fin <- INvenTree_data 
INvenTree_data_fin$tot_area <- INvenTree_data_fin$tot_area *100
# Define UI for application that draws a histogram

ui <- fluidPage(
        # Show a map
    sidebarLayout(
      sidebarPanel(
        numericRangeInput("PlotSize",
                    "Total study area (ha)",
                    min = 0.0005,
                    max = 850,
                    value = c(0.0005, 850), step = 0.0005),
        tags$p("min = 0.0005 ha, max = 850 ha"),
        numericRangeInput("Year",
                    "Publication year",
                    min = 1991,
                    max = 2023,
                    value = c(1991, 2023)),
        tags$p("min = 1991, max = 2023"),
        selectInput("Biome",'Biome', 
                    choices = c("All Biomes", sort(unique(INvenTree_data$BIOME_NAME)))),
        selectInput("Survey",'Survey type', 
                    choices = c("All plots", sort(unique(INvenTree_data$survey))))
      ),
      
      # Show a plot of the generated distribution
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

# Defining server
server <- function(input, output) {
  
  output$IndiaMap <- renderPlotly({
    inventree_dat_fil <- INvenTree_data_fin %>% 
      filter(area_keep ==1) %>% 
      filter(tot_area >= input$PlotSize[1] & tot_area <= input$PlotSize[2])
    inventree_dat_fil <- inventree_dat_fil %>% filter(Pub_Year >= input$Year[1] & tot_area <= input$Year[2]) 
    if(input$Biome != "All Biomes"){
      inventree_dat_fil <- inventree_dat_fil %>% 
        filter(biome_keep ==1) %>% 
        filter(BIOME_NAME == input$Biome)
    }
    if(input$Survey != "All plots"){
      inventree_dat_fil <- inventree_dat_fil %>% filter(survey == input$Survey)
    }
    #india_shp <- read_sf("Inventree_trial/Maps/in_shp 2/in.shp")
    India_plot <- ggplot(india_shp[2])+
      geom_sf(fill = "white")+
      theme_bw()+
      geom_point(data = inventree_dat_fil, aes(y = latitude_site_decimal, 
                                           x = longitude_site_decimal, 
                                           size = tot_area),
                 colour = "blue",  alpha = 0.2)+
      labs(y = "", x= "", size = "Total area (ha)") 
    India_plot <- India_plot %>% 
      add_trace(labels = c("R", "Python", "Java Script", "Matlab"),
                             text = c("textA", "TextB", "TextC", "TextD"),
                             hoverinfo = 'y')
    India_plot
  })
  
  output$SummaryTable <- DT::renderDT({
    inventree_dat_fil <- INvenTree_data_fin %>% filter(tot_area >= input$PlotSize)
    inventree_dat_fil <- INvenTree_data_fin %>% filter(Pub_Year >= input$Year)
    if(input$Biome != "All Biomes"){
      inventree_dat_fil <- inventree_dat_fil %>% filter(biome_keep ==1) %>% filter(BIOME_NAME == input$Biome)
    }
    if(input$Survey != "All plots"){
      inventree_dat_fil <- inventree_dat_fil %>% filter(survey == input$Survey)
    }
    
    SummaryTable <- inventree_dat_fil %>% 
      filter(tot_area >= input$PlotSize) %>% 
      select(Article.Title, Authors, Pub_Year, Source.Title, DOI) %>% 
      rename(Title = Article.Title,
             Year = Pub_Year,
             Journal = Source.Title) 
    DT::datatable(SummaryTable)
    
  })

  
  output$downloadData <- downloadHandler({
    filename = function() {paste("Inventree_Dat_", Sys.Date(), ".csv", sep = "")}
    content = function(fname) {
      inventree_dat_fil <- INvenTree_data_fin %>% 
        filter(area_keep ==1) %>% 
        filter(tot_area >= input$PlotSize[1] & tot_area <= input$PlotSize[2])
      inventree_dat_fil <- inventree_dat_fil %>% filter(Pub_Year >= input$Year[1] & tot_area <= input$Year[2])
      if(input$Biome != "All Biomes"){
        inventree_dat_fil <- inventree_dat_fil %>% 
          filter(biome_keep ==1) %>% 
          filter(BIOME_NAME == input$Biome)}
      if(input$Survey != "All plots"){
        inventree_dat_fil <- inventree_dat_fil %>% 
          filter(survey == input$Survey)}
      write.csv(inventree_dat_fil, file = fname)
      }
  }
  )
}

# Run the application 
shinyApp(ui = ui, server = server)


