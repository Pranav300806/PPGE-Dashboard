install.packages(c("shiny", "shinydashboard", "ggplot2", "dplyr", "DT"))
library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(DT)

# Load dataset
data <- read.csv("C:/Users/Sri Pranav/Downloads/PPGE.csv")

# UI
ui <- dashboardPage(
  dashboardHeader(title = "Global Indicators Dashboard"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview", tabName = "overview", icon = icon("dashboard")),
      
      selectInput("country", "Select Country:",
                  choices = unique(data$country),
                  selected = "Australia"),
      
      sliderInput("year", "Select Year Range:",
                  min = min(data$year),
                  max = max(data$year),
                  value = c(min(data$year), max(data$year)),
                  sep = "")
    )
  ),
  
  dashboardBody(
    fluidRow(
      valueBoxOutput("kpi1"),
      valueBoxOutput("kpi2"),
      valueBoxOutput("kpi3")
    ),
    
    fluidRow(
      box(title = "Academic Freedom Trend", width = 6, plotOutput("trendPlot")),
      box(title = "Trade vs Govt Spending", width = 6, plotOutput("scatterPlot"))
    ),
    
    fluidRow(
      box(title = "Top 10 Countries by Academic Freedom", width = 6, plotOutput("barPlot")),
      box(title = "Distribution of Govt Spending", width = 6, plotOutput("histPlot"))
    ),
    
    fluidRow(
      box(title = "Data Table", width = 12, DTOutput("table"))
    )
  )
)

# SERVER
server <- function(input, output) {
  
  filtered_data <- reactive({
    data %>%
      filter(country == input$country,
             year >= input$year[1],
             year <= input$year[2])
  })
  
  # KPI Boxes
  output$kpi1 <- renderValueBox({
    valueBox(
      round(mean(filtered_data()$v2catrauni, na.rm = TRUE), 2),
      "Academic Freedom",
      icon = icon("university"),
      color = "blue"
    )
  })
  
  output$kpi2 <- renderValueBox({
    valueBox(
      round(mean(filtered_data()$govtspendgdp, na.rm = TRUE), 2),
      "Govt Spending %",
      icon = icon("money-bill"),
      color = "green"
    )
  })
  
  output$kpi3 <- renderValueBox({
    valueBox(
      round(mean(filtered_data()$tradegdp, na.rm = TRUE), 2),
      "Trade % GDP",
      icon = icon("chart-line"),
      color = "yellow"
    )
  })
  
  # Trend Plot
  output$trendPlot <- renderPlot({
    ggplot(filtered_data(), aes(x = year, y = v2catrauni)) +
      geom_line(color = "blue") +
      geom_point(color = "red") +
      theme_minimal() +
      labs(x = "Year", y = "Academic Freedom Index")
  })
  
  # Scatter Plot
  output$scatterPlot <- renderPlot({
    ggplot(filtered_data(), aes(x = govtspendgdp, y = tradegdp)) +
      geom_point(color = "darkgreen", size = 3) +
      theme_minimal() +
      labs(x = "Govt Spending", y = "Trade GDP")
  })
  
  # Bar Plot (Top 10 Countries)
  output$barPlot <- renderPlot({
    top_data <- data %>%
      group_by(country) %>%
      summarise(avg = mean(v2catrauni, na.rm = TRUE)) %>%
      arrange(desc(avg)) %>%
      head(10)
    
    ggplot(top_data, aes(x = reorder(country, avg), y = avg)) +
      geom_bar(stat = "identity", fill = "steelblue") +
      coord_flip() +
      theme_minimal() +
      labs(x = "Country", y = "Average Score")
  })
  
  # Histogram (Distribution)
  output$histPlot <- renderPlot({
    ggplot(filtered_data(), aes(x = govtspendgdp)) +
      geom_histogram(bins = 20, fill = "orange") +
      theme_minimal() +
      labs(x = "Govt Spending", y = "Frequency")
  })
  
  # Data Table
  output$table <- renderDT({
    datatable(filtered_data(), options = list(pageLength = 10))
  })
}

# Run App
shinyApp(ui, server)