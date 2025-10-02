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
#India_shp <- read_sf("Inventree_trial/Maps/in_shp 2/in.shp")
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
                  choices = c("All plots", sort(unique(INvenTree_data_fin$survey)))),
      
      actionButton("reset_lasso", "Reset map selection"),
      downloadButton("download_selection", "Download Selected Data")
    ),
    
    # Generated Plot, table and download button
    mainPanel(
      tabsetPanel(
        id = 'page',
        tabPanel("Exploring INvenTree",
                 plotlyOutput("IndiaMap"),
                 DT::DTOutput("SummaryTable"))#,
        #tabPanel("Download data",
        #   downloadButton("downloadData", "Download Inventree Data"))
      )
      
    )
  )
)

# SERVER
server <- function(input, output) {
  # filtering data
  inventree_dat_fil <- reactive({
    df_filtered <-INvenTree_data_fin%>%filter(area_keep ==1)%>%
      filter(tot_area >= input$PlotSize[1] & tot_area <= input$PlotSize[2])%>% # filtering to data within selected area bound
      filter(Pub_Year >= input$Year[1] & Pub_Year <= input$Year[2])#%>%  # data filtering to data within selected year bound
    
    if(input$Biome!="All Biomes"){
      df_filtered<-df_filtered%>%filter(biome_keep==1)%>%filter(BIOME_NAME == input$Biome)
    }
    
    if(input$Survey != "All plots"){
      inventree_dat_fil <- inventree_dat_fil %>% filter(survey == input$Survey)
    }
    
    df_filtered
  })
  
  # Trigger to reset plot and clear selection
  reset_trigger <- reactiveVal(0)
  
  # When the reset button is clicked, increment the trigger
  observeEvent(input$reset_lasso, {
    reset_trigger(reset_trigger() + 1)
  })
  
  # Creating the output data set for the plot
  output$IndiaMap <- renderPlotly({
    
    reset_trigger() # reset the map
    
    # Making the plot
    India_plot <- ggplot()+
      geom_sf(data= India_shp[2], fill = "white")+
      theme_bw()+
      geom_point(data = inventree_dat_fil(), 
                 aes(y = latitude_site_decimal,
                     x = longitude_site_decimal,
                     size = tot_area),
                 colour = "blue",  alpha = 0.2)+
      labs(y = "", x= "", size = "Total area (ha)") 
    
    # Adding the hover text
    #India_plot <- India_plot %>% 
    #add_trace(labels = c("R", "Python", "Java Script", "Matlab"),
    #text = c("textA", "TextB", "TextC", "TextD"),
    #hoverinfo = 'y')
    
    plot_output<- ggplotly(India_plot, source="map")
    event_register(plot_output, "plotly_selected")
    
    plot_output
  })
  
  # capture lasso
  selected_data<-reactiveVal(NULL)
  
  observeEvent(event_data("plotly_selected", source = "map"), {
    sel <- event_data("plotly_selected", source = "map")
    
    if (!is.null(sel) && nrow(sel) > 0) {
      df <- inventree_dat_fil()
      selected_data(df[sel$pointNumber + 1, , drop = FALSE])
    }
  })
  
  observeEvent(input$reset_lasso, {
    reset_trigger(reset_trigger() + 1)  # re-render the plot
    selected_data(NULL)                 # clear selection explicitly
  })          
  
  
  # Output table
  output$SummaryTable <- DT::renderDT({
    # if selection is made on the map
    if (!is.null(selected_data())) {
      DT::datatable(selected_data()%>%
                      #filter(tot_area >= input$PlotSize) %>% 
                      select(Article.Title, Authors, Pub_Year, Source.Title, DOI) %>% 
                      rename(Title = Article.Title, Year = Pub_Year, Journal = Source.Title))
    } else {
      # Else show entire filtered dataset (based on inputs)
      DT::datatable(inventree_dat_fil()%>%
                      #filter(tot_area >= input$PlotSize) %>% 
                      select(Article.Title, Authors, Pub_Year, Source.Title, DOI) %>% 
                      rename(Title = Article.Title, Year = Pub_Year, Journal = Source.Title))
    }
  })
  
  
  
  ### Download data
  # downloading data
  output$download_selection <- downloadHandler(
    filename = function() {
      paste0("INvenTree_selected_data_", Sys.Date(), ".csv")
    },
    content = function(file) {
      data_to_download <- selected_data()
      
      # If nothing is selected, download the full filtered data
      if (is.null(data_to_download)) {
        data_to_download <- inventree_dat_fil()
      }
      
      # Optional: Select specific columns like in the table
      data_to_download <- data_to_download %>%
        select(Article.Title, Authors, Pub_Year, Source.Title, DOI) %>%
        rename(Title = Article.Title, Year = Pub_Year, Journal = Source.Title)
      
      # Write to file
      write.table(data_to_download, file, sep=";",row.names = FALSE, col.names = TRUE, quote = TRUE, na="")
    }
  )
}


# Run the application 
shinyApp(ui = ui, server = server)
