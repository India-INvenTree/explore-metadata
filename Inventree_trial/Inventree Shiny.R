#    http://shiny.rstudio.com/
library(shiny)
library(tidyverse)
library(leaflet)
library(sp)
library(sf)

INvenTree_data_fin <- INvenTree_data 
# Define UI for application that draws a histogram
ui <- fluidPage(
    # Application title
    titlePanel("Exploring India InvenTree"),
        # Show a map
    sidebarLayout(
      sidebarPanel(
        sliderInput("PlotSize",
                    "Size of plot (sq.km)",
                    min = 0.000005,
                    max = 8.5,
                    value = 0.000005),
        sliderInput("Year",
                    "Publication year",
                    min = 1991,
                    max = 2023,
                    value = 1991),
        
        selectInput("PaperAccess",'Paper Accessibility',
                    choices = c("All", sort(unique(INvenTree_data$Open_access)))),
        selectInput("DataAccess",'Data Accessibility',
                    choices = c("All", sort(unique(INvenTree_data$Data_access)))),
        selectInput("Biome",'Biome',
                    choices = c("All Biomes", sort(unique(INvenTree_data$BIOME_NAME)))),
        selectInput("Survey",'Survey type',
                    choices = c("All plots", sort(unique(INvenTree_data$survey))))

      ),
      
      # Show a plot of the generated distribution
      mainPanel(
        plotOutput("IndiaMap"),
        DT::DTOutput("SummaryTable")
      )
    )
   
)

# Defining server
server <- function(input, output) {
  
  output$IndiaMap <- renderPlot({
    inventree_dat_fil <- INvenTree_data_fin %>% filter(tot_area >= input$PlotSize)
    inventree_dat_fil <- inventree_dat_fil %>% filter(Pub_Year >= input$Year)
    if(input$DataAccess != "All"){
      inventree_dat_fil <- inventree_dat_fil %>% filter(Data_access == input$DataAccess)
    }
    if(input$PaperAccess != "All"){
      inventree_dat_fil <- inventree_dat_fil %>% filter(Open_access == input$PaperAccess)
    }
    if(input$Biome != "All Biomes"){
      inventree_dat_fil <- inventree_dat_fil %>% filter(biome_keep ==1) %>% filter(BIOME_NAME == input$Biome)
    }
    if(input$Survey != "All plots"){
      inventree_dat_fil <- inventree_dat_fil %>% filter(survey == input$Survey)
    }
    
    India_plot <- ggplot(india_shp[2])+
      geom_sf(fill = "white")+
      theme_bw()+
      geom_point(data = inventree_dat_fil, aes(y = latitude_site_decimal, 
                                           x = longitude_site_decimal, 
                                           size = tot_area),
                 colour = "blue",  alpha = 0.2)+
      labs(y = "", x= "")
    India_plot
  })
  
  output$SummaryTable <- DT::renderDT({
    inventree_dat_fil <- INvenTree_data_fin %>% filter(tot_area >= input$PlotSize)
    inventree_dat_fil <- INvenTree_data_fin %>% filter(Pub_Year >= input$Year)
    if(input$DataAccess != "All"){
      inventree_dat_fil <- inventree_dat_fil %>% filter(Data_access == input$DataAccess)
    }
    if(input$PaperAccess != "All"){
      inventree_dat_fil <- inventree_dat_fil %>% filter(Open_access == input$PaperAccess)
    }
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
}

# Run the application 
shinyApp(ui = ui, server = server)


