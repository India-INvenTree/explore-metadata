#    http://shiny.rstudio.com/
library(shiny)
library(tidyverse)
library(leaflet)
library(sp)
library(sf)


setwd("~/Documents/NCBS_PhD/Extras/InvenTree/Inventree_trial")
inventree_dat <- read.csv("lvl2_fill_combined.csv")

india_shp <- read_sf("in_shp/in.shp")

# Define UI for application that draws a histogram
ui <- fluidPage(
    # Application title
    titlePanel("Exploring India InvenTree"),
        # Show a map
    sidebarLayout(
      sidebarPanel(
        sliderInput("PlotSize",
                    "Size of plot (sq.m)",
                    min = 1,
                    max = 500000,
                    value = 1),
        selectInput("PaperAccess",'Paper Accessibility',choices = c("All papers","Open access","Not accessible" )),
        selectInput("DataAccess",'Data Accessibility',choices = c("All papers","Data Available","Data Unavailable" ))
      
      ),
      
      # Show a plot of the generated distribution
      mainPanel(
        plotOutput("IndiaMap"),
        dataTableOutput("SummaryTable")
      )
    )
   
)

# Defining server
server <- function(input, output) {
  
  output$IndiaMap <- renderPlot({
    inventree_dat_fil <- if(input$PaperAccess == "All papers" & input$DataAccess == "All papers"){
      inventree_dat %>% 
        filter(area>= input$PlotSize)
    } else if(input$PaperAccess == "All papers" & input$DataAccess != "All papers"){
      inventree_dat %>% 
        filter(area>= input$PlotSize) %>% 
        filter(Data_access == ifelse(input$DataAccess == "Data Available", "y",
                                     ifelse(input$DataAccess == "Data Unavailable", "n", T)))
      
    } else if(input$PaperAccess != "All papers" & input$DataAccess == "All papers"){
      inventree_dat %>% 
        filter(area>= input$PlotSize) %>% 
        filter(Open_access == ifelse(input$PaperAccess == "Open access", "y",
                                     ifelse(input$PaperAccess == "Not accessible", "n", T)))
    } else if (input$PaperAccess != "All papers" & input$DataAccess != "All papers"){
      inventree_dat %>% 
        filter(area>= input$PlotSize) %>% 
        filter(Open_access == ifelse(input$PaperAccess == "Open access", "y",
                                     ifelse(input$PaperAccess == "Not accessible", "n", T))) %>% 
        filter(Data_access == ifelse(input$DataAccess == "Data Available", "y",
                                     ifelse(input$DataAccess == "Data Unavailable", "n", T)))
    }
      
    India_plot <- ggplot(india_shp[2])+
      geom_sf(fill = "white")+
      theme_bw()+
      geom_point(data = inventree_dat_fil, aes(y = latitude_site_decimal, 
                                           x = longitude_site_decimal, 
                                           size = area),
                 colour = "blue",  alpha = 0.2)+
      labs(y = "", x= "")
    India_plot
  })
  
  output$SummaryTable <- DT::renderDT({
    inventree_dat_fil <- if(input$PaperAccess == "All papers" & input$DataAccess == "All papers"){
      inventree_dat %>% 
        filter(area>= input$PlotSize)
    } else if(input$PaperAccess == "All papers" & input$DataAccess != "All papers"){
      inventree_dat %>% 
        filter(area>= input$PlotSize) %>% 
        filter(Data_access == ifelse(input$DataAccess == "Data Available", "y",
                                     ifelse(input$DataAccess == "Data Unavailable", "n", T)))
      
    } else if(input$PaperAccess != "All papers" & input$DataAccess == "All papers"){
      inventree_dat %>% 
        filter(area>= input$PlotSize) %>% 
        filter(Open_access == ifelse(input$PaperAccess == "Open access", "y",
                                     ifelse(input$PaperAccess == "Not accessible", "n", T)))
    } else if (input$PaperAccess != "All papers" & input$DataAccess != "All papers"){
      inventree_dat %>% 
        filter(area>= input$PlotSize) %>% 
        filter(Open_access == ifelse(input$PaperAccess == "Open access", "y",
                                     ifelse(input$PaperAccess == "Not accessible", "n", T))) %>% 
        filter(Data_access == ifelse(input$DataAccess == "Data Available", "y",
                                     ifelse(input$DataAccess == "Data Unavailable", "n", T)))
    }
    
    SummaryTable <- inventree_dat_fil %>% 
      filter(area >= input$PlotSize) %>% 
      select(Article.Title, Authors, Pub_Year, Source.Title, DOI) %>% 
      rename(Title = Article.Title,
             Year = Pub_Year,
             Journal = Source.Title) 
    DT::datatable(SummaryTable)
    
  })
}

colnames(inventree_dat)
# Run the application 
shinyApp(ui = ui, server = server)





