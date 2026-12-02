library(shiny)
library(dplyr)
library(ggplot2)

source("script.R")

ui <- fluidPage(
  
  tags$h1("F1 Drivers Analysis"),
  tags$p("Participants: Asier Barreira, Aitor Espin and Nicolas Urrutia"),
  tags$hr(),
  
  wellPanel(
    selectInput(
      inputId = "graph_choice",
      label   = "Select a Graphic:",
      choices = c("1. Career Length (Years Active)",
                  "2. Race Starts vs. Podiums",
                  "3. Top Nationalities by Wins",
                  "4. Podium Rate by Driver Tier",
                  "5. Evolution of Points per Start")
    ),
    
    sliderInput(
      inputId = "decade_filter",
      label   = "Filter from Decade:",
      min     = min(drivers_transformed$Decade),
      max     = max(drivers_transformed$Decade),
      value   = min(drivers_transformed$Decade),
      step    = 10,
      sep     = ""
    )
  ),
  
  plotOutput("selected_plot"),
  tags$br(),
  tags$strong("Interpretation:"),
  textOutput("graph_interpretation")
)

server <- function(input, output) {
  
  filtered_drivers <- reactive({
    drivers_transformed %>%
      filter(Decade >= input$decade_filter)
  })
  
  output$selected_plot <- renderPlot({
    
    if (input$graph_choice == "1. Career Length (Years Active)") {
      ggplot(filtered_drivers(), aes(x = Years_Active)) +
        geom_histogram(binwidth = 1, fill = "steelblue", color = "white", alpha = 0.9) +
        labs(title = "Distribution of F1 Drivers' Years Active",
             x = "Years Active", y = "Number of Drivers") +
        theme_light()
      
    } else if (input$graph_choice == "2. Race Starts vs. Podiums") {
      ggplot(filtered_drivers(), aes(x = Race_Starts, y = Podiums, color = Driver_Tier)) +
        geom_point(alpha = 0.75, size = 2.5) +
        geom_smooth(method = "lm", se = FALSE, linetype = "dashed", color = "gray35") +
        labs(title = "Race Starts vs. Podiums by Driver Tier",
             x = "Race Starts", y = "Total Podiums", color = "Driver Tier") +
        theme_minimal()
      
    } else if (input$graph_choice == "3. Top Nationalities by Wins") {
      filtered_drivers() %>%
        group_by(Nationality) %>%
        summarise(Total_Wins = sum(Race_Wins, na.rm = TRUE)) %>%
        filter(Total_Wins > 0) %>%
        slice_max(order_by = Total_Wins, n = 10) %>%
        ggplot(aes(x = reorder(Nationality, Total_Wins), y = Total_Wins)) +
        geom_col(fill = "firebrick", alpha = 0.85) +
        coord_flip() +
        labs(title = "Top 10 F1 Nationalities by Total Race Wins",
             x = "Nationality", y = "Total Race Wins") +
        theme_minimal()
      
    } else if (input$graph_choice == "4. Podium Rate by Driver Tier") {
      filtered_drivers() %>%
        filter(Podiums > 0) %>%
        ggplot(aes(x = reorder(Driver_Tier, Podium_Rate, FUN = median), y = Podium_Rate, fill = Driver_Tier)) +
        geom_boxplot(alpha = 0.8, show.legend = FALSE) +
        labs(title = "Podium Rate Distribution Across Driver Tiers",
             x = "Driver Tier", y = "Podium Rate") +
        theme_minimal()
      
    } else if (input$graph_choice == "5. Evolution of Points per Start") {
      decade_summary %>%
        filter(Decade >= input$decade_filter) %>%
        ggplot(aes(x = Decade, y = Avg_Points_Start)) +
        geom_line(color = "darkgreen", linewidth = 1.2) +
        geom_point(color = "darkgreen", size = 3) +
        scale_x_continuous(breaks = decade_summary$Decade) +
        labs(title = "Evolution of Average Points per Start by Decade",
             x = "Decade", y = "Average Points per Start") +
        theme_minimal()
    }
  })
  
  output$graph_interpretation <- renderText({
    if (input$graph_choice == "1. Career Length (Years Active)") {
      "Most F1 drivers have relatively short careers, concentrated between 1 and 5 years active."
    } else if (input$graph_choice == "2. Race Starts vs. Podiums") {
      "There is a strong positive correlation between race starts and podiums, especially among top-tier drivers."
    } else if (input$graph_choice == "3. Top Nationalities by Wins") {
      "Historically, European nationalities (such as British, German, and French drivers) dominate total race wins."
    } else if (input$graph_choice == "4. Podium Rate by Driver Tier") {
      "Higher driver tiers show significantly higher median podium rates and greater consistency."
    } else if (input$graph_choice == "5. Evolution of Points per Start") {
      "Average points per start have increased notably in modern decades, largely due to scoring system changes."
    }
  })
}

shinyApp(ui = ui, server = server)
