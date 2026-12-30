#
# This is the server logic of a Shiny web application. You can run the
# application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/

library(shiny)
library(plotly)
library(sf)
library(leaflet)
library(data.table)

# Define server logic required to draw a histogram
function(input, output, session) {
  
  
  # ====================================================
  # Reactive value:
  # currently selected watershed
  # ====================================================
  
  selected_watershed <- reactiveVal(NULL)
  
  
  # ====================================================
  # Leaflet map
  # ====================================================
  
  output$wtsd_map <- renderLeaflet({
    
    leaflet() |>
      
      addProviderTiles(
        providers$OpenStreetMap
      ) |>
      
      addPolygons(
        data = wtsd_shp_lst,
        
        # Watershed name becomes click ID
        layerId = ~name,
        
        # Show watershed name on hover
        label = ~name,
        
        fillColor = "white",
        fillOpacity = 0.2,
        
        color = "black",
        weight = 2,
        opacity = 1,
        
        highlightOptions = highlightOptions(
          weight = 4,
          color = "black",
          fillOpacity = 0.4,
          bringToFront = TRUE
        )
      )
  })
  
  
  # ====================================================
  # Detect polygon click
  # ====================================================
  
  observeEvent(input$wtsd_map_shape_click, {
    
    click <- input$wtsd_map_shape_click
    
    req(click$id)
    
    # Ignore clicks on the highlight overlay
    if (!startsWith(click$id, "selected_")) {
      selected_watershed(as.character(click$id))
    }
    
    # selected_watershed(
    #   as.character(click$id)
    # )
    
  })
  
  
  # ====================================================
  # Highlight currently selected watershed
  # ====================================================
  
  observe({
    
    wtsd <- selected_watershed()
    
    req(wtsd)
    
    selected_shp <- wtsd_shp_lst[
      wtsd_shp_lst$name == wtsd,
    ]
    
    leafletProxy("wtsd_map") |>
      
      # Remove ONLY the old highlight layer
      clearGroup("selected") |>
      
      # Add new highlight
      addPolygons(
        data = selected_shp,
        
        group = "selected",
        
        # IMPORTANT:
        # use a DIFFERENT layerId from the original polygon
        layerId = ~paste0("selected_", name),
        
        fillColor = "black",
        fillOpacity = 0.25,
        
        color = "black",
        weight = 4,
        opacity = 1,
        
        label = ~name
      )
  })
  
  
  # ====================================================
  # Historical data
  # ====================================================
  
  selected_historical <- reactive({
    
    wtsd <- selected_watershed()
    
    req(wtsd)
    
    dat <- copy(
      historical_q[[wtsd]]
    )
    
    dat[, DateTime := as.Date(DateTime)]
    
    # Log axis requires positive values
    dat <- dat[q_cfs > 0]
    
    dat
  })
  
  
  # ====================================================
  # Future RCP data
  # ====================================================
  
  selected_future <- reactive({
    
    wtsd <- selected_watershed()
    
    req(wtsd)
    
    
    # --------------------------
    # RCP 4.5
    # --------------------------
    
    rcp45_dt <- copy(
      rcp45[[wtsd]]
    )
    
    rcp45_dt[, scenario := "RCP 4.5"]
    
    
    # --------------------------
    # RCP 8.5
    # --------------------------
    
    rcp85_dt <- copy(
      rcp85[[wtsd]]
    )
    
    rcp85_dt[, scenario := "RCP 8.5"]
    
    
    # Make sure dates are Date objects
    rcp45_dt[, DateTime := as.Date(DateTime)]
    rcp85_dt[, DateTime := as.Date(DateTime)]
    
    
    # Combine future scenarios
    dat <- rbindlist(
      list(
        rcp45_dt,
        rcp85_dt
      ),
      use.names = TRUE
    )
    
    
    # Log axis requires positive discharge
    dat <- dat[q_cfs > 0]
    
    dat
  })
  
  
  # ====================================================
  # Upper Plotly:
  # Historical discharge
  # ====================================================
  
  output$historical_plot <- renderPlotly({
    
    dat <- selected_historical()
    
    wtsd <- selected_watershed()
    
    
    plot_ly(
      data = dat,
      
      x = ~DateTime,
      y = ~q_cfs,
      
      type = "scatter",
      mode = "lines",
      
      line = list(
        color = "black"
      ),
      
      name = "Historical",
      
      hovertemplate = paste0(
        "<b>Historical</b><br>",
        "Date: %{x|%Y-%m-%d}<br>",
        "Discharge: %{y:.1f} cfs",
        "<extra></extra>"
      )
    ) |>
      
      layout(
        
        title = list(
          text = paste0(
            "Historical Monthly Discharge — ",
            wtsd
          )
        ),
        
        xaxis = list(
          title = "Date"
        ),
        
        yaxis = list(
          title = "Discharge (cfs)",
          type = "log"
        ),
        
        showlegend = FALSE,
        
        hovermode = "x unified",
        
        margin = list(
          l = 70,
          r = 20,
          b = 55,
          t = 55
        )
      )
  })
  
  
  # ====================================================
  # Lower Plotly:
  # RCP 4.5 + RCP 8.5
  # ====================================================
  
  output$future_plot <- renderPlotly({
    
    dat <- selected_future()
    
    wtsd <- selected_watershed()
    
    
    plot_ly(
      data = dat,
      
      x = ~DateTime,
      y = ~q_cfs,
      
      color = ~scenario,
      
      colors = c(
        "RCP 4.5" = "#2C7BB6",
        "RCP 8.5" = "#D7191C"
      ),
      
      type = "scatter",
      mode = "lines",
      
      hovertemplate = paste0(
        "<b>%{fullData.name}</b><br>",
        "Date: %{x|%Y-%m-%d}<br>",
        "Discharge: %{y:.1f} cfs",
        "<extra></extra>"
      )
    ) |>
      
      layout(
        
        title = list(
          text = paste0(
            "Projected Monthly Discharge — ",
            wtsd
          )
        ),
        
        xaxis = list(
          title = "Date"
        ),
        
        yaxis = list(
          title = "Discharge (cfs)",
          type = "log"
        ),
        
        legend = list(
          title = list(
            text = "Scenario"
          )
        ),
        
        hovermode = "x unified",
        
        margin = list(
          l = 70,
          r = 20,
          b = 55,
          t = 55
        )
      )
  })
  
  # ====================================================
  # Lower ggplot:
  # flood probability
  # ====================================================
  output$scatter_plot_1 <- renderPlot({
    
    wtsd <- selected_watershed()
    
    req(wtsd)
    
    plot_peak_time_series(site_nm = wtsd, 
                          df_peak_data = df_peak_streamflow, 
                          df_peak_ff = df_ff_analyses,
                          append_historic= FALSE)
  })
  
  
  # ====================================================
  # Lower ggplot:
  # flood probability
  # ====================================================
  output$scatter_plot_2 <- renderPlot({
    wtsd <- selected_watershed()
    
    req(wtsd)
    
    plot_ff_curves(site_nm = wtsd, 
                   df_ff_analyses=df_ff_analyses,
                   include_historic = FALSE)
  })
  
  
  # ====================================================
  # Analysis: n-day time series and frequency curves
  # ====================================================
  analysis_selection <- reactive({
    site_nm <- req(selected_watershed())
    req(input$nday, input$minmax)
    metric_nm <- paste0(input$nday, "day_", input$minmax)
    
    # # Both plots need an analysis for the selected site and metric.
    # # Check the smaller frequency table once for both plots.
    # shiny::validate(need(
    #   any(df_nday_high_analyses$site_name == site_nm &
    #         df_nday_high_analyses$metric == metric_nm, na.rm = TRUE),
    #   paste("No analysis available for", site_nm, "and", metric_nm)
    # ))
    
    list(site_nm = site_nm, metric_nm = metric_nm)
  })
  
  output$scatter_plot_3 <- renderPlot({
    selection <- analysis_selection()
    
    print(input$minmax)
    
    df_nday_ts_plt <- if (input$minmax == "min") df_nday_low_ts else df_nday_high_ts
    df_nday_freq_plt <- if(input$minmax == "min") df_nday_low_analyses else df_nday_high_analyses
    
    plot_nday_time_series(
      site_nm = selection$site_nm,
      metric_nm = selection$metric_nm,
      df_nday_ts = df_nday_ts_plt,
      df_nday_freq = df_nday_freq_plt
    )
  })
  
  output$scatter_plot_4 <- renderPlot({
    selection <- analysis_selection()
    df_nday_freq_plt <- if(input$minmax == "min") df_nday_low_analyses else df_nday_high_analyses
    
    plot_nday_ff_curves(
      site_nm = selection$site_nm,
      df_ff_analyses = df_nday_freq_plt,
      metric_nm = selection$metric_nm
    )
  })
  
}