# ---------------------------------------------------------------
# Author: Advait Patwardhan
# App: Global Happiness Atlas
# ---------------------------------------------------------------
# Dataset Source:
# This dashboard uses data from the World Happiness Report,
# accessed via the GitHub repository:
# https://github.com/catttcloud/World-Happiness-Analysis-Dashboard-Shiny-Project
#
# Visualization Inspiration:
# The structure and visual design of this dashboard were inspired
# by the above project.
#
# AI Assistance:
# Animation logic, design refinements, and interactivity enhancements
# were developed with support from Copilot AI by Microsoft.
# ---------------------------------------------------------------


# Load libraries
library(bslib)
library(shinydashboard)
library(shiny)
library(shinyWidgets)
library(ggplot2)
library(plotly)
library(dplyr)
library(tidyr)
library(readr)
library(threejs)

# Load data
country_data <- read_csv("Data_by_Country.csv")
year_data <- read_csv("Data_by_Year.csv")

# UI
ui <- dashboardPage(
  skin = "black",
  dashboardHeader(title = "Global Happiness Atlas"),
  dashboardSidebar(
    sidebarMenu(id = "tabs",
      menuItem("Welcome", tabName = "welcome", icon = icon("globe")),
      menuItem("Explorer", tabName = "explorer", icon = icon("search")),
      menuItem("Country Profiles", tabName = "profiles", icon = icon("flag")),
      menuItem("Design Your Index", tabName = "custom", icon = icon("sliders"))
    )
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML("
      .content-wrapper {
        padding: 10px;
      }
      .box {
        margin-bottom: 10px;
        box-shadow: 0 0 10px rgba(0,0,0,0.2);
        border-radius: 8px;
      }
      .box-body {
        padding: 10px;
      }
      .btn-info {
        background-color: #00bcd4;
        border-color: #0097a7;
        color: white;
      }
      .btn-info:hover {
        background-color: #0097a7;
        border-color: #00796b;
      }
      .main-header .logo {
        font-size: 20px;
      }
      .main-sidebar {
        width: 220px;
      }
      .content-wrapper, .main-header {
        margin-left: 220px;
      }
    "))
    ),
      
    tabItems(
      tabItem("welcome",
              fluidRow(
                column(width = 3,
                       div(style = "padding: 20px;",
                           h2("Welcome to the Global Happiness Atlas - 2023", 
                              style = "font-weight: bold; color: #00bcd4;"),
                           
                           p("This interactive dashboard invites you to explore global happiness through dynamic visualisations. 
       Discover how countries rank in happiness, compare contributing factors, and even design your own happiness index. 
       Click 'Begin the Journey' to start exploring.", 
                             style = "font-size: 16px; line-height: 1.6; color: #636363; word-wrap: break-word; text-align: justify;"),
                           
                           p("Our goal is to turn data into insight and insight into empathy. 
       Whether you're a researcher, policymaker, or simply curious about the state of global happiness, 
       this atlas offers a rich, interactive lens into how happiness is shaped across cultures, economies, and time. 
       Dive in and discover the stories behind the scores.", 
                             style = "font-size: 16px; line-height: 1.6; color: #636363; word-wrap: break-word; text-align: justify;"),
                           
                           br(), br(),
                           actionButton("startBtn", "Begin the Journey", class = "btn btn-info")
                       )
                ),
                column(width = 6,
                       plotlyOutput("welcomeMap", height = "600px")
                ),
                column(width = 3,
                       div(style = "height: 600px; display: flex; flex-direction: column; justify-content: space-between;",

                           div(style = "background-color: #74add1; color: white; padding: 1px; border-radius: 8px;",
                               h4(tagList(icon("arrow-up", style = "margin-right: 8px;"), "Global Maximum Happiness")), h3(textOutput("globalMax"))
                           ),
                           
                           div(style = "background-color: #fae6b1; color: black; padding: 1px; border-radius: 8px;",
                               h4(tagList(icon("chart-line", style = "margin-right: 8px;"), "Global Average Happiness")), h3(textOutput("globalAvg"))
                           ),
                           
                           div(style = "background-color: #f46d43; color: white; padding: 1px; border-radius: 8px;",
                               h4(tagList(icon("arrow-down", style = "margin-right: 8px;"), "Global Minimum Happiness")), h3(textOutput("globalMin"))
                           ),
                           
                           div(style = "background-color: #4575b4; color: white; padding: 1px; border-radius: 8px;",
                               h4(tagList(icon("smile", style = "margin-right: 8px;"), "Most Happy Country")), h3(textOutput("maxCountry"))
                           ),
                           
                           div(style = "background-color: #fee090; color: black; padding: 1px; border-radius: 8px;",
                               h4(tagList(icon("balance-scale", style = "margin-right: 8px;"), "Median Happiness Country")), h3(textOutput("medianCountry"))
                           ),
                           
                           div(style = "background-color: #d73027; color: white; padding: 1px; border-radius: 8px;",
                               h4(tagList(icon("frown", style = "margin-right: 8px;"), "Least Happy Country")), h3(textOutput("minCountry"))
                           )
                       )
                )
              )
              
      ),
      tabItem("explorer",
              fluidRow(
                column(width = 4,
                       box(width = 12, title = "What You're Looking At", status = "info", solidHeader = TRUE,
                           p("Explore how different factors like GDP, social support, and emotional well-being relate to happiness across countries and years. 
           Select a factor and year to see how it correlates with happiness scores globally. The scatterplot reveals the relationship between the chosen variable and happiness, helping you identify patterns, outliers, and trends across countries.")
                       ),
                       box(width = 12, title = "Explore Relationships", status = "info", solidHeader = TRUE,
                           selectInput("xvar", "Choose a Factor", choices = c(
                             "Log GDP per capita",
                             "Social support",
                             "Healthy life expectancy at birth",
                             "Freedom to make life choices",
                             "Generosity",
                             "Perceptions of corruption",
                             "Positive affect",
                             "Negative affect"
                           )),
                           sliderInput("yearSelect", "Select Year", min = min(year_data$year), max = max(year_data$year), value = max(year_data$year), step = 1, sep = "")
                       )
                ),
                column(width = 8,
                       box(width = 12, title = "Happiness Scatterplot", status = "info", solidHeader = TRUE,
                           plotlyOutput("scatterPlot", height = "500px")
                       )
                )
              )
      ),
      tabItem("profiles",
              fluidRow(
                column(width = 7,
                       box(width = 12, title = "What You're Looking At", status = "info", solidHeader = TRUE,
                           p("Explore how happiness has changed over time for a selected country, and which factors contribute most to its overall happiness. Select a country and view its happiness trends and average factor profile. The line chart shows how the country's happiness score has evolved across years. The radar chart highlights the key contributing factors normalized for fair comparison.")
                       ),
                       box(width = 12, title = "Happiness Over Time", status = "info", solidHeader = TRUE,
                           plotlyOutput("happinessLinePlot", height = "480px")
                       )
                ),
                column(width = 5,
                       box(width = 12, title = "Country Explorer", status = "info", solidHeader = TRUE,
                           selectInput("countrySelect", "Choose a Country", choices = unique(year_data$`Country name`), selected = "Australia")
                       ),
                       box(width = 12, title = "Factor Contributions", status = "info", solidHeader = TRUE,
                           plotlyOutput("factorRadarPlot", height = "477px")
                       )
                ),
              )
      ),
      tabItem("custom",
              fluidRow(
                column(width = 4,
                       box(width = 12, title = "What You're Looking At", status = "info", solidHeader = TRUE,
                           p("Adjust the weights of key happiness factors to build your own index. See how countries rank and compare on your custom scale.")
                       ),
                       box(width = 12,
                           sliderInput("weight_gdp", "GDP Weight", min = 0, max = 1, value = 0.8, step = 0.1),
                           sliderInput("weight_support", "Social Support Weight", min = 0, max = 1, value = 0.8, step = 0.1),
                           sliderInput("weight_health", "Healthy Life Expectancy Weight", min = 0, max = 1, value = 0.8, step = 0.1),
                           sliderInput("weight_freedom", "Freedom Weight", min = 0, max = 1, value = 0.8, step = 0.1),
                           sliderInput("weight_generosity", "Generosity Weight", min = 0, max = 1, value = 0.8, step = 0.1),
                           sliderInput("weight_corruption", "Corruption Weight", min = 0, max = 1, value = 0.8, step = 0.1)
                       )
                ),
                
                column(width = 8,
                       fluidRow(
                         column(width = 6,
                                box(width = 12, title = "Top 10 Countries", status = "success", solidHeader = TRUE,
                                    plotlyOutput("top10Plot", height = "250px")
                                )
                         ),
                         column(width = 6,
                                box(width = 12, title = "Bottom 10 Countries", status = "danger", solidHeader = TRUE,
                                    plotlyOutput("bottom10Plot", height = "250px")
                                )
                         )
                       ),
                       fluidRow(
                         box(width = 12, title = "Global Custom Happiness Index", status = "info", solidHeader = TRUE,
                             plotlyOutput("customMap", height = "355px")
                         )
                       )
                )
              )
      )
    )
  )
)

# Server
server <- function(input, output, session) {
  
  # Welcome map
  output$welcomeMap <- renderPlotly({
    df <- country_data
    
    # Compute global min and max once
    global_min <- round(min(df$`Ladder score`, na.rm = TRUE), 2)
    global_max <- round(max(df$`Ladder score`, na.rm = TRUE), 2)
    
    # Create custom tooltip
    df <- df %>%
      mutate(tooltip = paste0(
        "<b>", `Country name`, "</b><br>",
        "Happiness Score: ", round(`Ladder score`, 2), "<br>",
        "Lower Bound: ", round(`lowerwhisker`, 2), "<br>",
        "Upper Bound: ", round(`upperwhisker`, 2)
      ))
    
    plot_geo(df) %>%
      add_trace(
        locations = ~`Country name`,
        locationmode = "country names",
        z = ~`Ladder score`,
        zmin = 0,
        zmax = 8,
        text = ~tooltip,
        hoverinfo = "text",
        type = "scattergeo",
        mode = "markers",
        marker = list(
          size = ~`Ladder score` * 3,
          line = list(width = 0.5, color = "gray")
        ),
        colorscale = list(
          list(0, "#d73027"),
          list(0.125, "#f46d43"),
          list(0.25, "#fdae61"),
          list(0.375, "#fee090"),
          list(0.5, "#e0f3f8"),
          list(0.625, "#abd9e9"),
          list(0.75, "#74add1"),
          list(0.875, "#4575b4"),
          list(1, "#4575b4")
        ),
        colorbar = list(
          title = list(text = "Happiness Index", font = list(size = 14)),
          len = 0.8
        )
      ) %>%
      layout(
        title = list(
          text = "<b>The Happiness Globe</b>",
          font = list(size = 22, color = "#00bcd4"),
          x = 0.5,
          xanchor = "center",
          pad = list(t = 40, b = 20)
        ),
        margin = list(t = 80),
        geo = list(
          showland = TRUE,
          landcolor = "lightgray",
          projection = list(type = "orthographic")
        )
      )
  })
  
  
  # Global Summary
  output$globalAvg <- renderText({
    round(mean(country_data$`Ladder score`, na.rm = TRUE), 2)
  })
  
  output$globalMin <- renderText({
    round(min(country_data$`Ladder score`, na.rm = TRUE), 2)
  })
  
  output$globalMax <- renderText({
    round(max(country_data$`Ladder score`, na.rm = TRUE), 2)
  })
  
  output$medianCountry <- renderText({
    median_score <- median(country_data$`Ladder score`, na.rm = TRUE)
    closest <- country_data %>%
      mutate(diff = abs(`Ladder score` - median_score)) %>%
      arrange(diff) %>%
      slice(1)
    closest$`Country name`
  })
  
  output$maxCountry <- renderText({
    country_data %>%
      filter(`Ladder score` == max(`Ladder score`, na.rm = TRUE)) %>%
      pull(`Country name`)
  })
  
  output$minCountry <- renderText({
    country_data %>%
      filter(`Ladder score` == min(`Ladder score`, na.rm = TRUE)) %>%
      pull(`Country name`)
  })
  
  # Click Begin the journey button
  observeEvent(input$startBtn, {
    updateTabItems(session, "tabs", "explorer")
  })
  
  
  # Scatterplot
  output$scatterPlot <- renderPlotly({
    df <- year_data %>% filter(year == input$yearSelect)
    xvar <- input$xvar
    
    p <- ggplot(df, aes(x = !!sym(xvar), y = `Ladder score`, 
                        text = paste0("Country: ", `Country name`, "<br>",
                                      xvar, ": ", round(!!sym(xvar), 2), "<br>",
                                      "Happiness Score: ", round(`Ladder score`, 2)))) +
      geom_point(color = "#00bcd4", size = 3, alpha = 0.7) +
      geom_smooth(method = "lm", se = FALSE, color = "#d73027") +
      labs(x = xvar, y = "Happiness Score",
           title = paste("Happiness vs", xvar, "in", input$yearSelect)) +
      scale_y_continuous(breaks = seq(1, 10, by = 1)) +
      theme_minimal()
    
    ggplotly(p, tooltip = "text") %>%
      layout(transition = list(duration = 600, easing = "cubic-in-out"))
  })
  
  # Line chart
  output$happinessLinePlot <- renderPlotly({
    df <- year_data %>% filter(`Country name` == input$countrySelect)
    
    p <- ggplot(df, aes(x = year, y = `Ladder score`)) +
      geom_line(color = "skyblue", linewidth = 1) +
      geom_point(aes(text = paste0("In ", year, ", the happiness score of ", input$countrySelect, " was ", round(`Ladder score`, 2))),
                 size = 2) +
      scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, 1)) +
      labs(
        title = paste(input$countrySelect),
        x = "Year",
        y = "Happiness Score"
      ) +
      theme_minimal()
    
    ggplotly(p, tooltip = "text") %>%
      layout(transition = list(duration = 600, easing = "cubic-in-out"))
  })
  
  # Factor radar chart
  output$factorRadarPlot <- renderPlotly({
    # Select and rename relevant columns
    df <- year_data %>% filter(`Country name` == input$countrySelect) %>%
      summarise(
        GDP = mean(`Log GDP per capita`, na.rm = TRUE),
        Support = mean(`Social support`, na.rm = TRUE),
        Health = mean(`Healthy life expectancy at birth`, na.rm = TRUE),
        Freedom = mean(`Freedom to make life choices`, na.rm = TRUE),
        Generosity = mean(`Generosity`, na.rm = TRUE),
        Corruption = mean(`Perceptions of corruption`, na.rm = TRUE)
      ) %>%
      pivot_longer(everything(), names_to = "Factor", values_to = "RawValue")
    
    # Normalize using min-max scaling across all countries
    norm_df <- year_data %>%
      group_by(`Country name`) %>%
      summarise(
        GDP = mean(`Log GDP per capita`, na.rm = TRUE),
        Support = mean(`Social support`, na.rm = TRUE),
        Health = mean(`Healthy life expectancy at birth`, na.rm = TRUE),
        Freedom = mean(`Freedom to make life choices`, na.rm = TRUE),
        Generosity = mean(`Generosity`, na.rm = TRUE),
        Corruption = mean(`Perceptions of corruption`, na.rm = TRUE)
      ) %>%
      pivot_longer(-`Country name`, names_to = "Factor", values_to = "Value") %>%
      group_by(Factor) %>%
      mutate(NormValue = (Value - min(Value, na.rm = TRUE)) / 
               (max(Value, na.rm = TRUE) - min(Value, na.rm = TRUE))) %>%
      filter(`Country name` == input$countrySelect) %>%
      mutate(tooltip = paste0("For ", input$countrySelect, ", normalized contribution of ", Factor, " is ", round(NormValue, 2)))
    
    # Plot radar chart with tooltip
    plot_ly(
      type = 'scatterpolar',
      r = norm_df$NormValue,
      theta = norm_df$Factor,
      text = norm_df$tooltip,
      hoverinfo = 'text',
      fill = 'toself',
      marker = list(color = '#00bcd4')
    ) %>%
      layout(
        polar = list(radialaxis = list(visible = TRUE, range = c(0, 1))),
        title = paste(input$countrySelect),
        transition = list(duration = 700, easing = "cubic-in-out")
      )
  })
  
  # Reactive block to compute custom index
  customIndexData <- reactive({
    df <- country_data
    
    # Compute custom index using weighted sum
    df$CustomIndex <- input$weight_gdp       * df$`Log GDP per capita value` +
      input$weight_support   * df$`Social support value` +
      input$weight_health    * df$`Healthy life expectancy value` +
      input$weight_freedom   * df$`Freedom to make life choices value` +
      input$weight_generosity* df$`Generosity value` +
      input$weight_corruption* (1 - df$`Perceptions of corruption value`)  # inverse corruption
    
    df <- df %>% filter(!is.na(CustomIndex))  # remove rows with missing index
    df
  })
  
  # Top 10 countries by custom index
  output$top10Plot <- renderPlotly({
    df <- customIndexData() %>% arrange(desc(CustomIndex)) %>% slice(1:10)
    
    p <- ggplot(df, aes(x = reorder(`Country name`, CustomIndex), y = CustomIndex,
                        text = paste0("Custom Happiness Index: ", round(CustomIndex, 2)))) +
      geom_bar(stat = "identity", fill = "#4caf50") +
      coord_flip() +
      labs(x = "", y = "Custom Happiness Index") +
      theme_minimal()
    
    ggplotly(p, tooltip = "text") %>%
      layout(transition = list(duration = 600, easing = "cubic-in-out"))
  })
  
  # Bottom 10 countries by custom index
  output$bottom10Plot <- renderPlotly({
    df <- customIndexData() %>% arrange(CustomIndex) %>% slice(1:10)
    
    p <- ggplot(df, aes(x = reorder(`Country name`, CustomIndex), y = CustomIndex,
                        text = paste0("Custom Happiness Index: ", round(CustomIndex, 2)))) +
      geom_bar(stat = "identity", fill = "#f44336") +
      coord_flip() +
      labs(x = "", y = "Custom Happiness Index") +
      theme_minimal()
    
    ggplotly(p, tooltip = "text") %>%
      layout(transition = list(duration = 600, easing = "cubic-in-out"))
  })
  
  # Custom happiness index map
  output$customMap <- renderPlotly({
    df <- customIndexData()
    
    plot_geo(df) %>%
      add_trace(
        locations = ~`Country name`,
        locationmode = "country names",
        z = ~CustomIndex,
        text = ~paste("Country:", `Country name`, "<br>Custom Happiness Index:", round(CustomIndex, 2)),
        hoverinfo = "text",
        colorscale = list(
          list(0, "#d73027"),
          list(0.125, "#f46d43"),
          list(0.25, "#fdae61"),
          list(0.375, "#fee090"),
          list(0.5, "#e0f3f8"),
          list(0.625, "#abd9e9"),
          list(0.75, "#74add1"),
          list(0.875, "#4575b4"),
          list(1, "#4575b4")
        ),
        zmin = min(df$CustomIndex, na.rm = TRUE),
        zmax = max(df$CustomIndex, na.rm = TRUE),
        marker = list(line = list(color = "gray", width = 0.5))
      ) %>%
      colorbar(title = "Custom Happiness Index") %>%
      layout(
        geo = list(showframe = FALSE, showcoastlines = FALSE, projection = list(type = "equirectangular")),
        transition = list(duration = 800, easing = "cubic-in-out")
      )
  })
  
}

# Run app
shinyApp(ui, server)
