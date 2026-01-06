# Load necessary libraries
library(shiny)
library(ggplot2)
library(plotly)
library(dplyr)
library(sf)
library(leaflet)
library(shinyjs)
library(tidyverse)
library(lubridate)
library(shinycssloaders)
library(patchwork)
library(forecast)
library(tibble)
library(scales) 

# Load the dataset
rice_data <- read.csv("rice-retail-cleaned.csv")

# Convert Price Date to Date format and extract Month
rice_data$Price.Date <- dmy(rice_data$Price.Date) # Convert Price.Date to Date format
rice_data$Month <- month(rice_data$Price.Date, label = TRUE, abbr = FALSE)  # Full month names

# Calculate Inflation Rate (if not precomputed)
rice_data <- rice_data %>%
  arrange(Price.Date) %>%
  mutate(
    Inflation.Rate = (Price - lag(Price)) / lag(Price) * 100
  )

# UI for the application
ui <- fluidPage(
  useShinyjs(),
  # Custom CSS styling
  tags$head(
    tags$style(HTML("
      body {
        font-family: Arial, sans-serif;
        margin: 0;
        padding: 0;
      }
      .gradient-header {
        background: linear-gradient(to right, #264653, #4ca1af, #c4e0e5, #f8e16c, #ffc2b4);
        color: #333;
        padding: 10px 20px;
        display: flex;
        justify-content: space-between;
        align-items: center;
        box-shadow: 0 2px 5px rgba(0, 0, 0, 0.1);
        position: sticky;
        top: 0;
        z-index: 1000;
      }
      .gradient-header img {
        height: 70px;
        width: auto;
      }
      .nav-links {
        display: flex;
        gap: 20px;
        font-size: 18px;
        font-weight: bold;
      }
      .nav-links a {
        text-decoration: none;
        color: #333;
        transition: color 0.3s ease;
      }
      .nav-links a:hover {
        color: #4ca1af;
        text-decoration: underline;
      }
      .hero-section {
        position: relative;
        height: 690px;
        background: url('IconBG.jpg') no-repeat center center/cover;
        display: flex;
        justify-content: center;
        align-items: center;
        color: white;
        text-align: center;
        padding: 20px;
        margin-bottom: 30px;
      }
      .hero-section .overlay {
        position: absolute;
        top: 0;
        left: 0;
        width: 100%;
        height: 100%;
        background: rgba(0, 0, 0, 0.4);
        padding: 20px;
      }
      .hero-section .content {
        position: relative;
        z-index: 2;
      }
      .hero-section h1 {
        font-size: 50px;
        font-weight: bolder;
        margin: 0;
        color: #f8e16c;
      }
      .hero-section p {
        font-size: 1.2em;
      }
      
      #home {
        background-color: #ffffff;
        text-align: center;
        display: flex;
        justify-content: center;
        align-items: center;
        flex-direction: column;
      }
      
      #dashboard {
        background-color: #ffffff
        margin-top: 100px;
      }
      
     .card {
        background: #f6f2f2; /* Pure white background for a clean look */
        border-radius: 8px; /* Slightly rounded corners */
        box-shadow: 0px 4px 6px rgba(0, 0, 0, 0.1); /* Subtle shadow for elevation */
        padding: 20px; /* Padding inside the card */
        text-align: center; /* Align text to the left */
        margin-bottom: 10px; /* Add space between cards */
        transition: transform 0.3s ease, box-shadow 0.3s ease; /* Smooth hover effect */
        display: flex; /* Flex layout for content alignment */
        flex-direction: column; /* Vertical content flow */
        width: 500px; /* Consistent width */
        height: 300px; /* Consistent height */
     }
    
     .card2 {
        background: #f6f2f2; /* Pure white background for a clean look */
        border-radius: 8px; /* Slightly rounded corners */
        box-shadow: 0px 4px 6px rgba(0, 0, 0, 0.1); /* Subtle shadow for elevation */
        padding: 20px; /* Padding inside the card */
        text-align: center; /* Align text to the left */
        margin-bottom: 50px; /* Add space between cards */
        transition: transform 0.3s ease, box-shadow 0.3s ease; /* Smooth hover effect */
        display: flex; /* Flex layout for content alignment */
        flex-direction: column; /* Vertical content flow */
        margin-top: 100px;
     }
     
      .card21 {
        background: #f6f2f2; /* Pure white background for a clean look */
        border-radius: 8px; /* Slightly rounded corners */
        box-shadow: 0px 4px 6px rgba(0, 0, 0, 0.1); /* Subtle shadow for elevation */
        padding: 20px; /* Padding inside the card */
        text-align: center; /* Align text to the left */
        margin-bottom: 50px; /* Add space between cards */
        transition: transform 0.3s ease, box-shadow 0.3s ease; /* Smooth hover effect */
        display: flex; /* Flex layout for content alignment */
        flex-direction: column; /* Vertical content flow */
      }
      
      .card3 {
          background: #f6f2f2; /* Pure white background for a clean look */
          border-radius: 8px; /* Slightly rounded corners */
          box-shadow: 0px 4px 6px rgba(0, 0, 0, 0.1); /* Subtle shadow for elevation */
          padding: 20px; /* Padding inside the card */
          text-align: center; /* Align text to the center */
          margin-bottom: 20px; /* Add space between cards */
          transition: transform 0.3s ease, box-shadow 0.3s ease; /* Smooth hover effect */
          display: flex; /* Flex layout for content alignment */
          flex-direction: column; /* Vertical content flow */
          justify-content: center; /* Center content vertically */
          align-items: center; /* Center content horizontally */
          width: 1570px;
      }
      
      .card:hover {
        transform: translateY(-5px); /* Slight lift effect on hover */
        box-shadow: 0px 6px 12px rgba(0, 0, 0, 0.15); /* More pronounced shadow on hover */
      }
      
      .card-title {
        font-size: 1.5em; /* Larger title font size */
        font-weight: bold; /* Bold text for emphasis */
        margin-bottom: 15px; /* Space below the title */
        color: #333333;
        text-align: left/* Darker text color for contrast */
      }
      
      .card-section{
              align-content: center;
      }
      
      .card-body {
              width: 1000px; /* Consistent width */
      }
      
      .highlight {
        text-align: center;
        justify-content: center;
        flex-direction: column;
        font-size: 3em; /* Make the highlight number larger */
        font-weight: bold; /* Bold for emphasis */
        color: #44bd32; /* Green for positive numbers */
        margin: 10px 0; /* Space above and below the number */
      }
      
      .sub-highlight {
        text-align: center;
        flex-direction: column;
        font-size: 1.2em; /* Slightly larger sub-highlight text */
        color: #e74c3c; /* Red for negative/alert text */
        margin-top: 10px; /* Space above the sub-highlight */
      }
      .alps-phase-normal {
        color: #44bd32;
      }
      
      .alps-phase-alert {
        color: gold;
      }
      
      .alps-phase-stress {
        color: orange;
      }
      
      .alps-phase-crisis {
        color: red;
      }

      .alps-phase-default {
        color: grey;
      }
      
      .filters {
        display: flex;
        justify-content: space-between;
        margin-bottom: 20px;
        gap: 10px;
      }
      
      .filters select {
        padding: 10px;
        border: 1px solid #ccc;
        border-radius: 5px;
      }
      
      .section {
        margin: 20px;
        font-family: Arial, sans-serif;
        text-align: center;
      }
      
      h2 {
        color: #333;
        margin-bottom: 20px;
      }
      
      
      .developers-container {
        display: flex;
        justify-content: space-evenly;
        align-items: center;
        margin-top: 30px;
      }
      
      .developer-card {
        text-align: center;
        margin: 10px;
        flex: 1;
      }
      
      .profile-pic {
        border-radius: 50%;
        width: 150px;
        height: 150px;
        object-fit: cover;
      }
      
      h5 {
        margin: 15px 0 5px 0;
        font-size: 1.2em;
        font-weight: bold;
        color: #333;
      }
      
      a {
        color: #007bff;
        text-decoration: none;
      }
      
      a:hover {
        text-decoration: underline;
      }
"
                    
    ))
  ),
  
  
  # Header Section
  div(
    class = "gradient-header",
    img(src = "logo.png"),
    
    div(class = "nav-links",
        a("HOME", href = "#home", class = "active"),
        a("DASHBOARD", href = "#dashboard"),
        a("ABOUT", href = "#about")
    )
  ),
  
  # Hero Section
  div(
    id = "home",
    class = "hero-section",
    div(class = "overlay"),
    div(class = "content",
        h1("Mabuhay!"),
        p("Stay updated on rice prices and inflation trends in the Philippines.")
    )
  ),
  
  # Home  Card Section
  div(
    id = "home",
    fluidRow(
      column(12,
             div(
               class = "filters",
               selectInput("inflation_month", "Select Month",
                           choices = unique(format(rice_data$Price.Date, "%B"))),
               selectInput("inflation_year", "Select Year",
                           choices = unique(format(rice_data$Price.Date, "%Y"))),
               selectInput("price_region", "Select Region",
                           choices = unique(rice_data$Admin.1), selected = unique(rice_data$Admin.1)[1]),
               selectInput("price_commodity", "Select Rice Class",
                           choices = unique(rice_data$Commodity), selected = unique(rice_data$Commodity)[1])
             )
      )
    ),
    fluidRow(
      column(4,
             div(class = "card",
                 div(class = "card-title", "Inflation Rate"),
                 h2(class = "highlight", textOutput("inflation_rate") %>% withSpinner(color = "#4ca1af") ),
                 p(class = "sub-highlight", textOutput("inflation_change"))
             )
      ),
      column(4,
             div(class = "card",
                 div(class = "card-title", "Price Overview"),
                 h2(class = "highlight", textOutput("price_overview") %>% withSpinner(color = "#2a9d8f") ),
                 p(class = "sub-highlight", textOutput("price_change"))
             )
      ),
      column(4,
             div(class = "card",
                 div(class = "card-title", "ALPS Phase"),
                 h2(id = "alps-phase", class = "highlight stress", uiOutput("alps_phase") %>% withSpinner(color = "#e9c46a") )
             )
      )
    ),
    fluidRow(
      column(12,
             div(
               class = "card3",
               div(
                 class = "card-header d-flex justify-content-between align-items-center",
                 h4("Regional Price by Rice Class", class = "card-title"),  # Title in the upper left
                 div(
                   class = "card-body",
                   DT::dataTableOutput("price_table") %>% withSpinner(color = "#4ca1af")  # Add table with spinner
                 )
               )
             )
      )
    )
  ),
  
  # Dashboard Section
  div(
    id = "dashboard",
    fluidRow(
      column(6, div(class = "card2",
                    div(class = "card-title", "Price by Class and Region"),
                    div(class = "card-section",
                        fluidRow(
                          column(4, selectInput("select_month", "Select Month", choices = unique(rice_data$Month))),
                          column(4, selectInput("select_year", "Select Year", choices = unique(format(rice_data$Price.Date, "%Y")))),
                          column(4, selectInput(  "select_commodity", "Select Rice Class", 
                                                  choices = unique(rice_data$Commodity),  # Populate with commodities
                                                  selected = unique(rice_data$Commodity)[1]),
                          ))),
                    leafletOutput("map", height = 1560) %>% withSpinner(color = "#4ca1af"))),
      
      column(6, div(class = "card2",
                    div(class = "card-title", "Monthly Rice Sales Comparison"),
                    div(class = "card-section",
                        fluidRow(
                          column(4, selectInput("select_month", "Select Month", choices = unique(rice_data$Month))),
                          column(4, selectInput("price_year", "Select Year", choices = unique(format(rice_data$Price.Date, "%Y")))),
                          column(4, selectInput("price_regions", "Select Regions", choices = unique(rice_data$Admin.1), selected = c("Region1"), multiple = FALSE))
                        ),
                        plotOutput("price_chart", width = "100%", height = "450px") %>% withSpinner(color = "#2a9d8f")
                    ))),
      
      column(6, div(class = "card21",
                    div(class = "card-title", "Inflation Rate and Price"),
                    div(class = "filters",
                        fluidRow(
                          column(4, selectInput("region", "Select Region",
                                                choices = c("National Capital region", 
                                                            "Autonomous region in Muslim Mindanao", 
                                                            "Cordillera Administrative region", 
                                                            "Region I", "Region II", "Region III", 
                                                            "Region IV-A", "Region IV-B", "Region V", 
                                                            "Region VI", "Region VII", "Region VIII", 
                                                            "Region IX", "Region X", 
                                                            "Region XI", "Region XII", "Region XIII"))),
                          
                          column(4, selectInput("rice_class", "Select Rice Class",
                                                choices = c("Rice (regular, milled)", "Rice (well milled)", "Rice (milled, superior)"))),
                          
                          column(4, selectInput("selected_year", 
                                                label = "Select Year", 
                                                choices = as.character(2020:year(Sys.Date())))),
                          
                          column(4, selectInput("selected_month", "Select Starting Month",
                                                choices = month.name)),
                          
                          column (4, selectInput("forecast_period", 
                                                 label = "Select Forecast Period",
                                                 choices = c("3 months", "6 months", "9 months", "1 year", "3 years")))
                        )),
                    plotlyOutput("inflationForecastPlot") %>% withSpinner(color = "#e9c46a"),
                    plotlyOutput("riceForecastPlot") %>% withSpinner(color = "#e9c46a")))
    )
  ),
  
  
  # About Section
  div(
    id = "about",
    div(
      class = "card3", 
      id = "about-card", 
      style = "
      padding: 30px; 
      margin: auto; 
      border: 1px solid #ddd; 
      border-radius: 10px; 
      box-shadow: 0 4px 8px rgba(0, 0, 0, 0.1); 
      background-color: #f9f9f9;
      width: 1580px
      height: 600px",
      
      h2("About"),
      HTML(
        "<p>                 &nbsp           </p><p>                 &nbsp           </p><p>                 &nbsp           </p>
       <p style='font-size: 18px;'> A dashboard that displays the overview of inflation trends and rice prices across the Philippines. It provides a detailed analysis and forecast of inflation rates and rice prices for various rice classes, tailored to each region in the country.</p>
       <p style='font-size: 18px;'> The datasets are sourced from the Humanitarian Data Exchange (HDX) and the World Food Programme (WFP) to ensure accuracy and reliability.</p>
       <p style='font-size: 18px;'> This dashboard is developed as part of our Learning Evidence requirement for the subject Applied Data Science in our 3rd year of the Computer Science program.</p>
       <p>                 &nbsp           </p><p>                 &nbsp           </p>
       <h4 style='font-size: 24px;' >Developers:</h4>
       <p>                 &nbsp           </p><p>                 &nbsp           </p><p>                 &nbsp           </p>
       <div style='display: flex; justify-content: center; gap: 30px;'>
          <div style='text-align: center;'>
             <img src='des.png' style='border-radius: 50%; border: 4px solid #4ca1af; width: 150px; height: 150px;'>
             <h3 style='margin-top: 10px; font-size: 18px;'>Desiree Joice F. Boo</h3>
             <p style='font-size: 16px;'>BS - Computer Science Student<br>University of Southeastern Philippines<br>Email: <a href='mailto:djfboo00089@usep.edu.ph'>djfboo00089@usep.edu.ph</a></p>
          </div>
          <div style='text-align: center;'>
             <img src='roj.png' style='border-radius: 50%; border: 4px solid #4ca1af; width: 150px; height: 150px;'>
             <h3 style='margin-top: 10px; font-size: 18px;'>Rojelyn Laguinan</h3>
             <p style='font-size: 16px;'>BS - Computer Science Student<br>University of Southeastern Philippines<br>Email: <a href='mailto:rlaguinan01491@usep.edu.ph'>rlaguinan01491@usep.edu.ph</a></p>
          </div>
          <div style='text-align: center;'>
             <img src='remart.png' style='border-radius: 50%; border: 4px solid #4ca1af; width: 150px; height: 150px;'>
             <h3 style='margin-top: 10px; font-size: 18px;'>Remart S. Maynantay</h3>
             <p style='font-size: 16px;'>BS - Computer Science Student<br>University of Southeastern Philippines<br>Email: <a href='mailto:rsmaynantay01498@usep.edu.ph'>rsmaynantay01498@usep.edu.ph</a></p>
          </div></div></div></div>
       </div>"
      )
    )
  )
  
)


# Server logic
server <- function(input, output, session) {
  
  # Inflation Rate
  output$inflation_rate <- renderText({
    month_year <- paste(input$inflation_month, input$inflation_year)
    month_data <- rice_data %>%
      filter(format(Price.Date, "%B %Y") == month_year)
    avg_inflation <- mean(month_data$Inflation.Rate, na.rm = TRUE)
    paste0(round(avg_inflation, 1), "%")
  })
  
  # Render Inflation Change
  output$inflation_change <- renderText({
    month_year <- paste(input$inflation_month, input$inflation_year)
    month_data <- rice_data %>%
      filter(format(Price.Date, "%B %Y") == month_year)
    
    change <- mean(month_data$Inflation.Rate, na.rm = TRUE) - 
      mean(rice_data$Inflation.Rate, na.rm = TRUE)
    
    paste0(ifelse(change >= 0, "+", ""), round(change, 2), "% MoM")
  })
  
  # Render Price Overview
  output$price_overview <- renderText({
    month_year <- paste(input$inflation_month, input$inflation_year)
    region_data <- rice_data %>%
      filter(Admin.1 == input$price_region, 
             Commodity == input$price_commodity, 
             format(Price.Date, "%B %Y") == month_year) # Filter by selected month and year
    
    avg_price <- mean(region_data$Price, na.rm = TRUE)
    paste0("₱", round(avg_price, 2))
  })
  
  # Render Price Change
  output$price_change <- renderText({
    month_year <- paste(input$inflation_month, input$inflation_year)
    region_data <- rice_data %>%
      filter(Admin.1 == input$price_region, 
             Commodity == input$price_commodity, 
             format(Price.Date, "%B %Y") == month_year) # Filter by selected month and year
    
    overall_avg_price <- rice_data %>%
      filter(format(Price.Date, "%B %Y") == month_year) %>% # Compare against the overall average for the same month and year
      summarize(avg_price = mean(Price, na.rm = TRUE)) %>%
      pull(avg_price)
    
    change <- mean(region_data$Price, na.rm = TRUE) - overall_avg_price
    paste0(ifelse(change >= 0, "+", ""), "₱", round(change, 2))
  })
  
  # Reactive dataset for the table
  filtered_table_data <- reactive({
    rice_data %>%
      filter(
        format(Price.Date, "%B") == input$inflation_month, 
        format(Price.Date, "%Y") == input$inflation_year
      ) %>%
      select(Admin.1, Commodity, Price) %>%
      rename(
        Region = Admin.1,
        `Rice Class` = Commodity,
        `Price` = Price
      )  
  })
  
  # Render the table
  output$price_table <- DT::renderDataTable({
    filtered_table_data()
  }, options = list(pageLength = 20))  # Customize table options
  
  #ALPS Phase
  output$alps_phase <- renderUI({
    month_year <- paste(input$inflation_month, input$inflation_year)
    region_phase <- rice_data %>%
      filter(Admin.1 == input$price_region,
             Commodity == input$price_commodity,
             format(Price.Date, "%B %Y") == month_year) %>%
      summarize(ALPS.Phase = first(ALPS.Phase)) %>%
      pull(ALPS.Phase)
    
    # Assign classes based on the ALPS Phase
    phase_class <- switch(region_phase,
                          "Normal" = "alps-phase-normal",
                          "Alert" = "alps-phase-alert",
                          "Stress" = "alps-phase-stress",
                          "Crisis" = "alps-phase-crisis",
                          "alps-phase-default") # Default class
    
    # Render the phase text with the appropriate class
    div(class = phase_class, region_phase)
  })
  
  
  # Render the map
  output$map <- renderLeaflet({
    # Read the GeoJSON data for the map
    ph_geojson_path <- "ph.json"
    ph_map <- st_read(ph_geojson_path)
    ph_map$region_id <- tolower(ph_map$id)
    rice_data$Region.ID <- tolower(rice_data$Region.ID)
    
    # Filter the data by the selected commodity
    filtered_rice_data <- rice_data %>%
      filter(Commodity == input$select_commodity,
             format(Price.Date, "%B") == input$select_month, 
             format(Price.Date, "%Y") == input$select_year
      )
    
    # Merge filtered rice data with GeoJSON
    merged_map <- ph_map %>%
      left_join(filtered_rice_data, by = c("region_id" = "Region.ID"))
    
    # Define phase colors
    phase_colors <- c(
      "Normal" = "forestgreen",
      "Alert"  = "gold",
      "Stress" = "orange",
      "Crisis" = "red"
    )
    
    # Add colors to the merged map
    merged_map$color <- phase_colors[merged_map$ALPS.Phase]
    merged_map$color[is.na(merged_map$color)] <- "grey"
    
    # Render the Leaflet map
    leaflet(data = merged_map) %>%
      addTiles() %>%  # Add default OpenStreetMap tiles
      addPolygons(
        fillColor = ~color,  # Fill regions based on ALPS phase color
        weight = 1,         # Border weight
        opacity = 1,        # Border opacity
        color = "black",    # Border color
        fillOpacity = 0.7,  # Fill opacity
        highlightOptions = highlightOptions(
          weight = 3,
          color = "#666",
          fillOpacity = 0.9,
          bringToFront = TRUE
        ),
        label = ~paste0(
          "Region: ", name, "
          ",
          "ALPS Phase: ", ALPS.Phase
        ),  # Hover label with region and ALPS phase
        labelOptions = labelOptions(
          style = list("font-weight" = "bold", "font-size" = "12px"),
          textsize = "15px",
          direction = "auto"
        )
      ) %>%
      addLegend(
        "bottomright",
        colors = phase_colors,
        labels = names(phase_colors),
        title = "ALPS Phase",
        opacity = 1
      ) %>%
      setView(lng = 121, lat = 12, zoom = 6.3)  # Center on the Philippines
  })
  
  
  
  
  #BARCHART
  # Reactive filtering for price_chart
  filtered_data <- reactive({
    rice_data %>%
      # Convert Total.Sales and ensure Price.Date is a Date object
      mutate(
        Total.Sales = as.numeric(gsub(",", "", Total.Sales)),
        Price.Date = as.Date(Price.Date, format = "%Y-%m-%d") 
      ) %>%
      # Filter the data based on user inputs (Year, Month, Region)
      filter(
        format(Price.Date, "%B") == input$select_month, 
        format(Price.Date, "%Y") == input$price_year,
        Admin.1 %in% input$price_regions  
      )
  })
  
  # Render the price_chart plot
  output$price_chart <- renderPlot({
    data_to_plot <- filtered_data()
    
    # Summarize the total sales by commodity and Price Segment
    commodity_summary <- data_to_plot %>%
      group_by(Commodity) %>%
      summarize(Total.Sales = sum(Total.Sales, na.rm = TRUE), .groups = "drop") %>%
      mutate(
        Price_Segment = case_when(
          Total.Sales <= 10000000 ~ "Low-Sales",
          Total.Sales > 10000000 & Total.Sales <= 66000000 ~ "Medium-Sales",
          Total.Sales > 66000000 ~ "High-Sales",
          TRUE ~ "Out of Range"
        )
      )
    
    # Define custom colors for Price Segments
    custom_colors <- c("Low-Sales" = "#2a9d8f", "Medium-Sales" = "#e9c46a", "High-Sales" = "#e76f51")
    
    # Plot for commodities with price segments
    ggplot(commodity_summary, aes(x = Commodity, y = Total.Sales, fill = Price_Segment)) +
      geom_bar(stat = "identity", position = "dodge") +
      theme_minimal() +
      labs(
        title = paste("Total Sales by Commodity for", input$price_month, input$price_year),
        x = "Commodity", y = "Total Sales"
      ) +
      scale_y_continuous(labels = comma) +
      scale_fill_manual(values = custom_colors, name = "Price Segment") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) 
  })
  
  
  
  
  
  #FOR FORECASTING FROM ROJ
  
  # Load and preprocess the dataset
  rice_data1 <- reactive({
    rice_data1 <- read.csv("rice-retail.csv")
    
    rice_data1 <- rice_data1 %>%
      distinct() %>%
      mutate(Price.Date = dmy(Price.Date)) %>%
      filter(year(Price.Date) != 2000)
    
    numeric_cols <- sapply(rice_data1, is.numeric)
    rice_data1[, numeric_cols] <- lapply(rice_data1[, numeric_cols], function(x) {
      ifelse(is.na(x), mean(x, na.rm = TRUE), x)
    })
    
    categorical_cols <- sapply(rice_data1, is.character)
    rice_data1[, categorical_cols] <- lapply(rice_data1[, categorical_cols], function(x) {
      ifelse(is.na(x), names(sort(table(x), decreasing = TRUE))[1], x)
    })
    
    return(rice_data1)
  })
  
  generate_forecast_plot <- function(data, region, selected_year, selected_month, forecast_period, type) {
    # Filter and process data
    if (type == "Price in Peso (₱)") {
      data_filtered <- data %>%
        filter(tolower(trimws(Admin.1)) == tolower(trimws(region)),
               tolower(trimws(Commodity)) == tolower(trimws(input$rice_class)),
               year(Price.Date) == as.numeric(selected_year),
               month(Price.Date) >= match(selected_month, month.name))
      
      y_col <- "Price"
      title <- "Rice Price Forecast"
      line_color <- "#156064"  # Color for rice price forecast
    } else {
      data_filtered <- data %>%
        filter(tolower(trimws(Admin.1)) == tolower(trimws(region)),
               year(Price.Date) == as.numeric(selected_year),
               month(Price.Date) >= match(selected_month, month.name))
      
      y_col <- "Inflation.Rate"
      title <- "Inflation Rate Forecast"
      line_color <- "#e76f51"  # Color for inflation rate forecast
    }
    
    if (nrow(data_filtered) == 0) {
      return(NULL)
    }
    
    ts_data <- ts(data_filtered[[y_col]], frequency = 12, start = c(as.numeric(selected_year), match(selected_month, month.name)))
    model <- auto.arima(ts_data)
    
    forecast_periods <- switch(forecast_period,
                               "3 months" = 3,
                               "6 months" = 6,
                               "9 months" = 9,
                               "1 year" = 12,
                               "3 years" = 36)
    
    forecast_result <- forecast(model, h = forecast_periods)
    
    forecast_df <- data.frame(
      Date = seq(from = as.Date(paste(selected_year, match(selected_month, month.name), "01", sep = "-")),
                 by = "month", length.out = length(forecast_result$mean)),
      Forecast = as.numeric(forecast_result$mean),
      Lower80 = as.numeric(forecast_result$lower[, 1]),
      Upper80 = as.numeric(forecast_result$upper[, 1]),
      Lower95 = as.numeric(forecast_result$lower[, 2]),
      Upper95 = as.numeric(forecast_result$upper[, 2])
    )
    
    gg <- ggplot(forecast_df, aes(x = Date)) +
      geom_line(aes(y = Forecast), color = line_color, size = 1.2) +  # Apply color based on type
      geom_ribbon(aes(ymin = Lower80, ymax = Upper80), fill = adjustcolor(line_color, alpha.f = 0.4), alpha = 0.4) +
      geom_ribbon(aes(ymin = Lower95, ymax = Upper95), fill = adjustcolor(line_color, alpha.f = 0.2), alpha = 0.2) +
      labs(title = paste(title, "-", region, selected_year, forecast_period), x = "Date", y = type) +
      theme_minimal()
    
    ggplotly(gg)
  }
  
  
  output$riceForecastPlot <- renderPlotly({
    generate_forecast_plot(rice_data1(), input$region, input$selected_year, input$selected_month, input$forecast_period, "Price in Peso (₱)")
  })
  
  output$inflationForecastPlot <- renderPlotly({
    generate_forecast_plot(rice_data1(), input$region, input$selected_year, input$selected_month, input$forecast_period, "Inflation Rate (%)")
  })
}

# Run the application
shinyApp(ui = ui, server = server)  
