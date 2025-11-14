library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)

# Load dataset
nutrition <- read.csv("nutrition_clean.csv")

# UI ----
ui <- dashboardPage(
  skin = "red",
  
  dashboardHeader(title = "Global Nutrition Dashboard"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview", tabName = "overview", icon = icon("dashboard")),
      menuItem("Country Analysis", tabName = "country", icon = icon("globe")),
      menuItem("Compare Indicators", tabName = "compare", icon = icon("bar-chart"))
    )
  ),
  
  dashboardBody(
    
    tags$head(tags$style(HTML("
      .small-box { border-radius: 10px; }
      .content-wrapper { background-color: #fff5f5; }
      h2, h3, h4 { color: #b30000; }
    "))),
    
    tabItems(
      
      # 1. OVERVIEW TAB ----
      tabItem(tabName = "overview",
              fluidRow(
                valueBoxOutput("avg_stunting", width = 4),
                valueBoxOutput("avg_wasting", width = 4),
                valueBoxOutput("avg_overweight", width = 4)
              ),
              fluidRow(
                box(
                  title = "Stunting Rate by Country", width = 12, status = "danger", solidHeader = TRUE,
                  plotOutput("stuntingPlot", height = "350px")
                )
              )
      ),
      
      # 2. COUNTRY ANALYSIS TAB ----
      tabItem(tabName = "country",
              fluidRow(
                box(
                  width = 4, status = "danger", solidHeader = TRUE,
                  selectInput("country", "Select Country",
                              choices = unique(nutrition$Country))
                ),
                box(
                  width = 8, title = "Nutrition Indicators", status = "danger", solidHeader = TRUE,
                  plotOutput("countryPlot", height = "350px")
                )
              )
      ),
      
      # 3. COMPARE INDICATORS TAB ----
      tabItem(tabName = "compare",
              fluidRow(
                box(
                  width = 4, status = "danger", solidHeader = TRUE,
                  selectInput("indicator", "Select Indicator",
                              choices = c("StuntingRate", "WastingRate", "OverweightRate"))
                ),
                box(
                  width = 8, title = "Indicator Comparison", status = "danger", solidHeader = TRUE,
                  plotOutput("comparePlot", height = "350px")
                )
              )
      )
    )
  )
)

# SERVER ----
server <- function(input, output) {
  
  output$avg_stunting <- renderValueBox({
    valueBox(
      paste0(round(mean(nutrition$StuntingRate), 1), "%"),
      "Average Stunting",
      color = "red", icon = icon("child")
    )
  })
  
  output$avg_wasting <- renderValueBox({
    valueBox(
      paste0(round(mean(nutrition$WastingRate), 1), "%"),
      "Average Wasting",
      color = "red", icon = icon("heartbeat")
    )
  })
  
  output$avg_overweight <- renderValueBox({
    valueBox(
      paste0(round(mean(nutrition$OverweightRate), 1), "%"),
      "Average Overweight",
      color = "red", icon = icon("weight")
    )
  })
  
  output$stuntingPlot <- renderPlot({
    ggplot(nutrition, aes(x = reorder(Country, -StuntingRate), y = StuntingRate)) +
      geom_bar(stat = "identity", fill = "red") +
      theme_minimal() +
      labs(x = "Country", y = "Stunting (%)")
  })
  
  output$countryPlot <- renderPlot({
    country_data <- nutrition %>% filter(Country == input$country)
    
    df <- data.frame(
      Indicator = c("Stunting", "Wasting", "Overweight"),
      Value = unlist(country_data[, c("StuntingRate", "WastingRate", "OverweightRate")])
    )
    
    ggplot(df, aes(x = Indicator, y = Value, fill = Indicator)) +
      geom_bar(stat = "identity") +
      scale_fill_manual(values = c("darkred", "red3", "red4")) +
      theme_minimal() +
      labs(y = "Percentage")
  })
  
  output$comparePlot <- renderPlot({
    ggplot(nutrition, aes_string(x = "Country", y = input$indicator)) +
      geom_bar(stat = "identity", fill = "darkred") +
      theme_minimal() +
      labs(y = "Percentage", x = "Country")
  })
}

shinyApp(ui, server)
