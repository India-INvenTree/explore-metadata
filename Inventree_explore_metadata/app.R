#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#

library(shiny)

# Define UI for application that draws a histogram
ui <- fluidPage(
  sidebarLayout(
    sidebarPanel(
      sliderInput("PlotSize",
                  "Size of plot (sq.km)",
                  min = 0.000005,
                  max = 8.5,
                  value = c(0.000005, 8.5)),
      sliderInput("Year",
                  "Publication year",
                  min = 1991,
                  max = 2023,
                  value = c(1991, 2023)),
      selectInput("Biome",'Biome', 
                  choices = c("All Biomes", sort(unique(INvenTree_data$BIOME_NAME)))),
      selectInput("Survey",'Survey type', 
                  choices = c("All plots", sort(unique(INvenTree_data$survey))))
    )),
    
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


# Define server logic required to draw a histogram
server <- function(input, output) {
}

# Run the application 
shinyApp(ui = ui, server = server)
