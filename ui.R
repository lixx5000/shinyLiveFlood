#
# This is the user-interface definition of a Shiny web application. You can
# run the application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(leaflet)
library(plotly)

fluidPage(
  
  titlePanel("Watershed Discharge Explorer"),
  
  fluidRow(
    
    # ==================================================
    # LEFT: Leaflet map (unchanged)
    # ==================================================
    column(
      width = 3,
      
      leafletOutput(
        outputId = "wtsd_map",
        height = "800px"
      )
    ),
    
    # ==================================================
    # RIGHT: Two-tab plotting area
    # ==================================================
    column(
      width = 9,
      
      tabsetPanel(
        id = "plot_tabs",
        selected = "discharge",
        
        # ==============================================
        # TAB 1: Discharge
        # ==============================================
        tabPanel(
          title = "Discharge",
          value = "discharge",
          
          div(
            style = "
              height: 750px;
              display: flex;
              flex-direction: column;
              gap: 10px;
            ",
            
            # Historical discharge
            div(
              style = "
                flex: 1 1 0;
                min-height: 0;
              ",
              
              plotlyOutput(
                outputId = "historical_plot",
                height = "100%"
              )
            ),
            
            # Future discharge
            div(
              style = "
                flex: 1 1 0;
                min-height: 0;
              ",
              
              plotlyOutput(
                outputId = "future_plot",
                height = "100%"
              )
            )
          )
        ),
        
        # ==============================================
        # TAB 2: Frequency
        # ==============================================
        tabPanel(
          title = "Frequency",
          value = "frequency",
          
          div(
            style = "
              height: 750px;
              display: flex;
              flex-direction: row;
              gap: 10px;
            ",
            
            # Left frequency plot
            div(
              style = "
                flex: 1 1 0;
                min-width: 0;
                min-height: 0;
              ",
              
              plotOutput(
                outputId = "scatter_plot_1",
                height = "100%",
                width = "100%"
              )
            ),
            
            # Right frequency plot
            div(
              style = "
                flex: 1 1 0;
                min-width: 0;
                min-height: 0;
              ",
              
              plotOutput(
                outputId = "scatter_plot_2",
                height = "100%",
                width = "100%"
              )
            )
          )
        ),
        
        
        # ==============================================
        # TAB 3: Detailed Frequency
        # ==============================================
        tabPanel(
          title = "Analysis",
          value = "analysis",
          div(
            style = "
              display: flex;
              flex-direction: column;
              align-items: flex-start;
              text-align: left;
              padding-top: 12px;
            ",
            radioButtons(
              inputId = "minmax",
              label = "Flow statistic",
              choices = c("Min" = "min", "Max" = "max"),
              selected = "max",
              inline = TRUE
            ),
            radioButtons(
              inputId = "nday",
              label = "Duration (days)",
              choices = c("7", "30", "90"),
              selected = "30",
              inline = TRUE
            )
          ),
          fluidRow(
            column(
              width = 6,
              plotOutput("scatter_plot_3", height = "600px")
            ),
            column(
              width = 6,
              plotOutput("scatter_plot_4", height = "600px")
            )
          )
        )
      )
    )
  )
)