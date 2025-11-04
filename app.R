# ============================================================
# 🌦️ Weather Visualization Dashboard – Enhanced Edition
# Author: Chahat Shrivastava | Chandigarh University
# ============================================================

# Load libraries
library(shiny)
library(ggplot2)
library(plotly)
library(dplyr)
library(shinythemes)
library(shinycssloaders)
library(bslib)

# Load dataset
data <- read.csv("weather_data_extended.csv")

# ============================================================
# 🖥️ USER INTERFACE
# ============================================================
ui <- fluidPage(
  theme = shinytheme("flatly"),
  titlePanel(div("🌤️ Advanced Weather Data Visualization Dashboard",
                 style = "font-weight:bold; font-size:26px; text-align:center; color:#2C3E50")),
  
  sidebarLayout(
    sidebarPanel(
      h4("🔍 Filter & Customize", style = "color:#1A5276"),
      
      sliderInput("yearRange", "Select Year Range:",
                  min = min(data$Year), max = max(data$Year),
                  value = c(min(data$Year), max(data$Year)), step = 1),
      
      selectInput("parameter", "Select Parameter:",
                  choices = c("Mean_Temp", "Max_Temp", "Min_Temp", 
                              "Rainfall_mm", "Humidity_pct", "Wind_Speed_kmh"),
                  selected = "Mean_Temp"),
      
      selectInput("colorTheme", "Select Color Theme:",
                  choices = c("Tropical", "Ocean", "Sunset", "Forest"),
                  selected = "Tropical"),
      
      downloadButton("downloadData", "⬇️ Download Filtered Data"),
      br(), br(),
      tags$hr(),
      HTML("<b>Developed by:</b><br>Chahat Shrivastava<br><i>Chandigarh University</i>"),
      width = 3
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("📈 Trend Graph",
                 withSpinner(plotlyOutput("linePlot", height = "420px"))),
        
        tabPanel("🌧️ Rainfall Analysis",
                 withSpinner(plotlyOutput("rainPlot", height = "420px"))),
        
        tabPanel("🌡️ Temperature Comparison",
                 withSpinner(plotlyOutput("tempComparePlot", height = "420px"))),
        
        tabPanel("💨 Distribution Charts",
                 withSpinner(plotlyOutput("distPlot", height = "420px"))),
        
        tabPanel("📊 Summary Statistics",
                 fluidRow(
                   column(4, div(style="background:#EAF2F8; padding:15px; border-radius:10px; text-align:center;",
                                 h4("🌡️ Minimum"), textOutput("minVal"))),
                   column(4, div(style="background:#E8F8F5; padding:15px; border-radius:10px; text-align:center;",
                                 h4("🔥 Maximum"), textOutput("maxVal"))),
                   column(4, div(style="background:#FEF9E7; padding:15px; border-radius:10px; text-align:center;",
                                 h4("📉 Average"), textOutput("avgVal")))
                 ),
                 br(),
                 withSpinner(tableOutput("summaryTable"))),
        
        tabPanel("ℹ️ About Project",
                 h3("Weather Data Visualization Project"),
                 p("This interactive dashboard visualizes weather trends over multiple years using R Shiny.
                    Users can explore temperature, rainfall, humidity, and wind speed data interactively."),
                 tags$hr(),
                 h4("Developed by:"),
                 tags$p("👩‍💻 Chahat Shrivastava"),
                 tags$p("🎓 Chandigarh University"))
      )
    )
  )
)

# ============================================================
# ⚙️ SERVER
# ============================================================
server <- function(input, output) {
  
  # Define custom color themes
  color_palettes <- list(
    Tropical = c("#E67E22", "#2ECC71", "#F1C40F", "#1ABC9C"),
    Ocean = c("#3498DB", "#1ABC9C", "#16A085", "#2471A3"),
    Sunset = c("#F39C12", "#E74C3C", "#9B59B6", "#E67E22"),
    Forest = c("#27AE60", "#145A32", "#52BE80", "#1E8449")
  )
  
  # Filter data reactively
  filteredData <- reactive({
    subset(data, Year >= input$yearRange[1] & Year <= input$yearRange[2])
  })
  
  # ---------------------------
  # 📈 Line Graph
  # ---------------------------
  output$linePlot <- renderPlotly({
    p <- ggplot(filteredData(), aes(x = Year, y = .data[[input$parameter]])) +
      geom_line(color = color_palettes[[input$colorTheme]][1], size = 1.3) +
      geom_point(color = color_palettes[[input$colorTheme]][2], size = 2.5) +
      labs(title = paste("Trend of", input$parameter, "Over the Years"),
           x = "Year", y = input$parameter) +
      theme_minimal(base_size = 14)
    ggplotly(p, tooltip = c("x", "y"))
  })
  
  # ---------------------------
  # 🌧️ Rainfall Plot
  # ---------------------------
  output$rainPlot <- renderPlotly({
    p <- ggplot(filteredData(), aes(x = Year, y = Rainfall_mm, fill = Rainfall_mm)) +
      geom_bar(stat = "identity", color = "white", show.legend = FALSE) +
      scale_fill_gradient(low = color_palettes[[input$colorTheme]][3], high = color_palettes[[input$colorTheme]][4]) +
      labs(title = "Annual Rainfall Distribution", x = "Year", y = "Rainfall (mm)") +
      theme_minimal(base_size = 14)
    ggplotly(p, tooltip = c("x", "y"))
  })
  
  # ---------------------------
  # 🌡️ Temperature Comparison
  # ---------------------------
  output$tempComparePlot <- renderPlotly({
    df <- filteredData()
    p <- ggplot(df) +
      geom_line(aes(x = Year, y = Max_Temp, color = "Max Temp"), size = 1.2) +
      geom_line(aes(x = Year, y = Min_Temp, color = "Min Temp"), size = 1.2) +
      scale_color_manual(values = color_palettes[[input$colorTheme]][1:2]) +
      labs(title = "Comparison of Max and Min Temperatures", x = "Year", y = "Temperature (°C)", color = "Legend") +
      theme_minimal(base_size = 14)
    ggplotly(p)
  })
  
  # ---------------------------
  # 💨 Distribution Plot
  # ---------------------------
  output$distPlot <- renderPlotly({
    df <- filteredData()
    p <- ggplot(df, aes(x = Humidity_pct, y = Wind_Speed_kmh, color = Year)) +
      geom_point(size = 3) +
      scale_color_gradient(low = color_palettes[[input$colorTheme]][1], high = color_palettes[[input$colorTheme]][2]) +
      labs(title = "Humidity vs Wind Speed Distribution", x = "Humidity (%)", y = "Wind Speed (km/h)") +
      theme_minimal(base_size = 14)
    ggplotly(p)
  })
  
  # ---------------------------
  # 📊 Summary Outputs
  # ---------------------------
  output$summaryTable <- renderTable({
    df <- filteredData()
    data.frame(
      Parameter = input$parameter,
      Minimum = round(min(df[[input$parameter]], na.rm = TRUE), 2),
      Maximum = round(max(df[[input$parameter]], na.rm = TRUE), 2),
      Average = round(mean(df[[input$parameter]], na.rm = TRUE), 2)
    )
  })
  
  output$minVal <- renderText({
    paste(round(min(filteredData()[[input$parameter]], na.rm = TRUE), 2))
  })
  output$maxVal <- renderText({
    paste(round(max(filteredData()[[input$parameter]], na.rm = TRUE), 2))
  })
  output$avgVal <- renderText({
    paste(round(mean(filteredData()[[input$parameter]], na.rm = TRUE), 2))
  })
  
  # ---------------------------
  # 💾 Download Filtered Data
  # ---------------------------
  output$downloadData <- downloadHandler(
    filename = function() {
      paste("filtered_weather_data_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(filteredData(), file, row.names = FALSE)
    }
  )
}

# ============================================================
# 🚀 Run the Application
# ============================================================
shinyApp(ui = ui, server = server)
