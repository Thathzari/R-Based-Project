

####Renewable_Energy_Usage_Sampled####
story_question <- "Has renewable energy usage increased over time, and does it lead to higher cost savings?"


library(shiny)
library(shinyMobile)
library(apexcharter)
library(dplyr)
library(tidyr)
library(lubridate)
library(thematic)
library(ggplot2)

thematic_shiny(font = "auto")

set.seed(100)



# DATA PREPARATION

energy_trend <- data %>%
  group_by(Year, Energy_Source) %>%
  summarise(kWh = mean(Monthly_Usage_kWh, na.rm = TRUE), .groups = "drop")

energy_snapshot <- data %>%
  group_by(Energy_Source) %>%
  summarise(value = sum(Monthly_Usage_kWh, na.rm = TRUE))

energy_snapshot <- data.frame(
  name = energy_snapshot$Energy_Source,
  value = energy_snapshot$value
)

usage_vs_savings <- data.frame(
  Year = data$Year,
  Usage = data$Monthly_Usage_kWh,
  Savings = data$Cost_Savings_USD
) %>%
  pivot_longer(-Year, names_to = "metric", values_to = "value")

latest_year <- max(data$Year)
latest_data <- data %>% filter(Year == latest_year)

avg_usage <- mean(latest_data$Monthly_Usage_kWh, na.rm = TRUE)
avg_savings <- mean(latest_data$Cost_Savings_USD, na.rm = TRUE)

insight_text <- paste0(
  "Latest Year: Avg Usage = ", round(avg_usage,0),
  " kWh | Avg Savings = $", round(avg_savings,0)
)


# APP

shinyApp(
  ui = f7Page(
    title = "Renewable Energy Usage ",
    options = list(dark = TRUE, theme = "md", color = "darkblue"),
    
    f7TabLayout(
      navbar = f7Navbar(title = "Renewable Energy Usage"),
      
      f7Tabs(
        animated = FALSE,
        swipeable = TRUE,
        id = "tabset",
        
        # Trends
        f7Tab(
          tabName = "Trends",
          icon = f7Icon("graph_square"),
          f7Shadow(
            f7Card(
              title = "Energy Usage Trend",
              apexchartOutput("trendChart")
            )
          )
        ),
        
        # Snapshot
        f7Tab(
          tabName = "Snapshot",
          icon = f7Icon("chart_pie"),
          f7Shadow(
            f7Card(
              title = "Energy Distribution",
              apexchartOutput("snapshotChart")
            )
          )
        ),
        
        # Story  Tab (separate)
        f7Tab(
          tabName = "Story",
          icon = f7Icon("lightbulb"),
          
          f7BlockTitle("Research Question"),
          f7Block(strong(story_question)),
          
          f7BlockTitle("Key Insights"),
          f7Block(textOutput("storyText")),
          
          f7BlockTitle("Why This Matters"),
          f7Block("Renewable energy helps reduce costs and supports sustainable development.")
        ),

      
      
       # Insights
        f7Tab(
          tabName = "Insights",
          icon = f7Icon("money_dollar"),
          f7Shadow(
            f7Card(
              title = "Usage vs Savings",
              apexchartOutput("moneyChart")
            )
          ),
          
          f7Shadow(
            f7Card(
              title = "Key Insight",
              f7Block(textOutput("insightMessage"))
            )
          )
        ),
        
        #  Bar Chart
        f7Tab(
          tabName = "BarChart",
          icon = f7Icon("bars"),
          f7Shadow(
            f7Card(
              title = "Energy Usage by Source",
              plotOutput("barPlot")
            )
          )
        ),
        
        #  Histogram
        f7Tab(
          tabName = "Histogram",
          icon = f7Icon("chart_bar"),
          f7Shadow(
            f7Card(
              title = "Distribution of Energy Usage",
              plotOutput("histPlot")
            )
          )
        )
        
      )
    )
  ),
  
  server = function(input, output, session) {
    
    # Reactive inside server
    insight_text <- reactive({
      trend <- if(mean(diff(energy_trend$kWh)) > 0){
        "Renewable energy usage is increasing over time."
      } else {
        "Renewable energy usage is not consistently increasing."
      }
      savings_relation <- if(cor(data$Monthly_Usage_kWh, data$Cost_Savings_USD) > 0){
        "Higher energy usage is associated with higher cost savings."
      } else {
        "Energy usage does not strongly relate to savings."
      }
      paste("📊", trend, "💰", savings_relation)
    })
    
    # Trends
    output$trendChart <- renderApexchart({
      apex(data = energy_trend, type = "line", mapping = aes(x = Year, y = kWh, fill = Energy_Source))
    })
    
    #Pie chart
    output$snapshotChart <- renderApexchart({
      apex(data = energy_snapshot, type = "donut", mapping = aes(x = name, y = value))
    })
    
    #Insights
    output$moneyChart <- renderApexchart({
      apex(data = usage_vs_savings, type = "line", mapping = aes(x = Year, y = value, fill = metric))
    })
    
    #Story telling
    output$storyText <- renderText({ insight_text() })
    output$insightMessage <- renderText({ insight_text() })
    
    #Bar chart
    output$barPlot <- renderPlot({
      ggplot(data, aes(x = Energy_Source, y = Monthly_Usage_kWh, fill = Energy_Source)) +
        geom_col() +
        theme_minimal() +
        labs(title = "Energy Usage by Source", x = "Energy Source", y = "Usage (kWh)") +
        theme(legend.position = "none")
    })
   #Histogram
    output$histPlot <- renderPlot({
      ggplot(data, aes(x = Monthly_Usage_kWh)) +
        geom_histogram(binwidth = 50, fill = "lightgreen", color = "black") +
        theme_minimal() +
        labs(title = "Distribution of Energy Usage", x = "Usage (kWh)", y = "Count")
    })
    
  } 
)
  
