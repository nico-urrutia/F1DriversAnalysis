library(shiny)
library(bslib)
library(dplyr)
library(stringr)
library(tibble)
library(ggplot2)

# --- Clean Data Preparation (same logic as script.R, without console/plot side effects) ---
prepare_f1_data <- function(csv_path = "F1Drivers_Dataset.csv") {
  drivers <- read.csv(
    file = csv_path,
    header = TRUE,
    sep = ",",
    dec = ".",
    quote = "\"",
    na.strings = c("", "NA"),
    fileEncoding = "UTF-8"
  ) %>%
    as_tibble()

  drivers$Driver <- str_remove(drivers$Driver, "\\[.*?\\]")
  drivers$Nationality <- str_replace_all(drivers$Nationality, "\u00a0", ", ")
  drivers$Nationality[drivers$Nationality == "RAF"] <- "Russia"

  drivers_clean <- drivers %>%
    mutate(
      Points_minmax = (Points - min(Points)) / (max(Points) - min(Points)),
      Points_std = (Points - mean(Points)) / sd(Points)
    ) %>%
    arrange(desc(Championships), desc(Race_Wins))

  drivers_transformed <- drivers_clean %>%
    filter(Race_Starts > 0) %>%
    select(
      Driver, Nationality, Decade, Years_Active,
      Race_Entries, Race_Starts, Pole_Positions,
      Race_Wins, Podiums, Fastest_Laps, Points,
      Win_Rate, Podium_Rate, Points_Per_Entry,
      Champion, Championships, Points_minmax, Points_std
    ) %>%
    mutate(
      Champion = (Champion == "True"),
      Start_Efficiency = round(Race_Starts / Race_Entries, 3),
      Points_Per_Start = round(Points / Race_Starts, 2),
      Driver_Tier = factor(
        case_when(
          Championships > 0 ~ "World Champion",
          Race_Wins > 0     ~ "Race Winner",
          Podiums > 0       ~ "Podium Finisher",
          Points > 0        ~ "Points Scorer",
          TRUE              ~ "No Points"
        ),
        levels = c("World Champion", "Race Winner", "Podium Finisher", "Points Scorer", "No Points")
      )
    ) %>%
    arrange(desc(Championships), desc(Race_Wins), desc(Points))

  decade_summary <- drivers_transformed %>%
    group_by(Decade) %>%
    summarise(
      Total_Drivers = n(),
      Total_Champions = sum(Champion, na.rm = TRUE),
      Avg_Race_Starts = round(mean(Race_Starts, na.rm = TRUE), 1),
      Total_Wins = sum(Race_Wins, na.rm = TRUE),
      Max_Points = max(Points, na.rm = TRUE),
      Avg_Points_Start = round(mean(Points_Per_Start, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    arrange(Decade)

  drivers_transformed <- full_join(drivers_transformed, decade_summary, by = "Decade") %>%
    mutate(
      Points_vs_Decade_Avg = round(Points_Per_Start - Avg_Points_Start, 2)
    )

  list(
    drivers = drivers_transformed,
    decade_summary = decade_summary
  )
}

f1_data <- prepare_f1_data()
drivers_transformed <- f1_data$drivers

all_tiers <- levels(drivers_transformed$Driver_Tier)
min_decade <- min(drivers_transformed$Decade)
max_decade <- max(drivers_transformed$Decade)

# --- User Interface ---
ui <- page_sidebar(
  title = div(
    tags$span("F1 Drivers Analysis", style = "font-weight: 700;"),
    tags$small(
      " | Asier Barreira, Aitor Espin & Nicolas Urrutia",
      style = "font-size: 0.75em; opacity: 0.85; margin-left: 6px;"
    )
  ),
  theme = bs_theme(bootswatch = "flatly"),
  sidebar = sidebar(
    width = 310,
    selectInput(
      inputId = "graph_choice",
      label = "Select a Graphic:",
      choices = c(
        "1. Career Length (Years Active)",
        "2. Race Starts vs. Performance",
        "3. Top Nationalities by Wins",
        "4. Efficiency Rate by Driver Tier",
        "5. Evolution by Decade"
      )
    ),
    sliderInput(
      inputId = "decade_range",
      label = "Decade Range:",
      min = min_decade,
      max = max_decade,
      value = c(min_decade, max_decade),
      step = 10,
      sep = ""
    ),
    checkboxGroupInput(
      inputId = "tier_filter",
      label = "Driver Tiers:",
      choices = all_tiers,
      selected = all_tiers
    ),
    tags$hr(),

    # Graph-specific controls
    conditionalPanel(
      condition = "input.graph_choice == '1. Career Length (Years Active)'",
      sliderInput(
        inputId = "hist_binwidth",
        label = "Histogram Bin Width (Years):",
        min = 1,
        max = 5,
        value = 1,
        step = 1
      )
    ),
    conditionalPanel(
      condition = "input.graph_choice == '2. Race Starts vs. Performance'",
      selectInput(
        inputId = "scatter_y",
        label = "Y-Axis Metric:",
        choices = c(
          "Total Podiums" = "Podiums",
          "Race Wins" = "Race_Wins",
          "Career Points" = "Points"
        ),
        selected = "Podiums"
      ),
      checkboxInput(
        inputId = "show_trend",
        label = "Show Linear Trend Line",
        value = TRUE
      )
    ),
    conditionalPanel(
      condition = "input.graph_choice == '3. Top Nationalities by Wins'",
      sliderInput(
        inputId = "top_n_nat",
        label = "Number of Top Countries:",
        min = 5,
        max = 20,
        value = 10,
        step = 1
      )
    ),
    conditionalPanel(
      condition = "input.graph_choice == '4. Efficiency Rate by Driver Tier'",
      selectInput(
        inputId = "rate_metric",
        label = "Efficiency Metric:",
        choices = c(
          "Podium Rate (Podiums / Entries)" = "Podium_Rate",
          "Win Rate (Wins / Entries)" = "Win_Rate"
        ),
        selected = "Podium_Rate"
      ),
      checkboxInput(
        inputId = "show_points",
        label = "Overlay Individual Drivers",
        value = FALSE
      )
    ),
    conditionalPanel(
      condition = "input.graph_choice == '5. Evolution by Decade'",
      selectInput(
        inputId = "decade_metric",
        label = "Decade Metric:",
        choices = c(
          "Average Points per Start" = "Avg_Points_Start",
          "Average Race Starts" = "Avg_Race_Starts",
          "Total Race Wins" = "Total_Wins"
        ),
        selected = "Avg_Points_Start"
      )
    ),
    actionButton(
      inputId = "reset_filters",
      label = "Reset Filters",
      class = "btn-outline-secondary btn-sm w-100 mt-2"
    )
  ),

  # Main content tabs
  navset_card_tab(
    nav_panel(
      title = "Visualization",
      plotOutput(
        outputId = "selected_plot",
        height = "460px",
        hover = hoverOpts(id = "plot_hover", delay = 100, delayType = "debounce")
      ),
      uiOutput("hover_info"),
      tags$hr(),
      tags$strong("Dynamic Interpretation:"),
      uiOutput("graph_interpretation")
    ),
    nav_panel(
      title = "Filtered Data Explorer",
      textInput(
        inputId = "driver_search",
        label = "Search Driver or Nationality:",
        placeholder = "e.g., Alonso, United Kingdom, Senna..."
      ),
      tableOutput("drivers_table")
    )
  )
)

# --- Server Logic ---
server <- function(input, output, session) {

  observeEvent(input$reset_filters, {
    updateSliderInput(session, "decade_range", value = c(min_decade, max_decade))
    updateCheckboxGroupInput(session, "tier_filter", selected = all_tiers)
    updateSliderInput(session, "hist_binwidth", value = 1)
    updateSelectInput(session, "scatter_y", selected = "Podiums")
    updateCheckboxInput(session, "show_trend", value = TRUE)
    updateSliderInput(session, "top_n_nat", value = 10)
    updateSelectInput(session, "rate_metric", selected = "Podium_Rate")
    updateCheckboxInput(session, "show_points", value = FALSE)
    updateSelectInput(session, "decade_metric", selected = "Avg_Points_Start")
    updateTextInput(session, "driver_search", value = "")
  })

  filtered_drivers <- reactive({
    req(input$decade_range)
    drivers_transformed %>%
      filter(
        Decade >= input$decade_range[1],
        Decade <= input$decade_range[2],
        Driver_Tier %in% input$tier_filter
      )
  })

  filtered_decades <- reactive({
    df <- filtered_drivers()
    df %>%
      group_by(Decade) %>%
      summarise(
        Avg_Points_Start = round(mean(Points_Per_Start, na.rm = TRUE), 2),
        Avg_Race_Starts = round(mean(Race_Starts, na.rm = TRUE), 1),
        Total_Wins = sum(Race_Wins, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(Decade)
  })

  # Main plot output
  output$selected_plot <- renderPlot({
    df <- filtered_drivers()
    validate(
      need(
        nrow(df) > 0,
        "No drivers match the current filter selection. Try expanding the decade range or selecting more driver tiers."
      )
    )

    if (input$graph_choice == "1. Career Length (Years Active)") {
      ggplot(df, aes(x = Years_Active)) +
        geom_histogram(
          binwidth = input$hist_binwidth,
          fill = "steelblue",
          color = "white",
          alpha = 0.9
        ) +
        labs(
          title = "Distribution of F1 Drivers' Years Active",
          subtitle = paste0("Decades ", input$decade_range[1], "–", input$decade_range[2], " (n = ", nrow(df), " drivers)"),
          x = "Years Active",
          y = "Number of Drivers"
        ) +
        theme_light(base_size = 13)

    } else if (input$graph_choice == "2. Race Starts vs. Performance") {
      y_col <- input$scatter_y
      y_label <- switch(
        y_col,
        "Podiums" = "Total Podiums",
        "Race_Wins" = "Total Race Wins",
        "Points" = "Career Points"
      )

      p <- ggplot(df, aes(x = Race_Starts, y = .data[[y_col]], color = Driver_Tier)) +
        geom_point(alpha = 0.75, size = 2.8) +
        labs(
          title = paste("Race Starts vs.", y_label, "by Driver Tier"),
          subtitle = "Hover over any point to inspect the driver's career statistics",
          x = "Race Starts",
          y = y_label,
          color = "Driver Tier"
        ) +
        theme_minimal(base_size = 13)

      if (isTRUE(input$show_trend) && nrow(df) >= 3 && length(unique(df$Race_Starts)) > 1) {
        p <- p + geom_smooth(method = "lm", se = FALSE, linetype = "dashed", color = "gray35")
      }
      p

    } else if (input$graph_choice == "3. Top Nationalities by Wins") {
      nat_df <- df %>%
        group_by(Nationality) %>%
        summarise(Total_Wins = sum(Race_Wins, na.rm = TRUE), .groups = "drop") %>%
        filter(Total_Wins > 0) %>%
        slice_max(order_by = Total_Wins, n = input$top_n_nat)

      validate(
        need(
          nrow(nat_df) > 0,
          "No race wins recorded for the selected filters. Include 'World Champion' or 'Race Winner' tiers."
        )
      )

      ggplot(nat_df, aes(x = reorder(Nationality, Total_Wins), y = Total_Wins)) +
        geom_col(fill = "firebrick", alpha = 0.85) +
        geom_text(aes(label = Total_Wins), hjust = -0.2, size = 3.8) +
        coord_flip() +
        scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
        labs(
          title = paste("Top", nrow(nat_df), "F1 Nationalities by Total Race Wins"),
          subtitle = paste0("Decades ", input$decade_range[1], "–", input$decade_range[2]),
          x = "Nationality",
          y = "Total Race Wins"
        ) +
        theme_minimal(base_size = 13)

    } else if (input$graph_choice == "4. Efficiency Rate by Driver Tier") {
      metric_col <- input$rate_metric
      metric_label <- if (metric_col == "Podium_Rate") {
        "Podium Rate (Podiums / Race Entries)"
      } else {
        "Win Rate (Wins / Race Entries)"
      }

      rate_df <- df %>%
        filter(.data[[metric_col]] > 0)

      validate(
        need(
          nrow(rate_df) > 0,
          "No drivers with a positive rate in the current selection. Try including higher driver tiers."
        )
      )

      p <- ggplot(
        rate_df,
        aes(
          x = reorder(Driver_Tier, .data[[metric_col]], FUN = median),
          y = .data[[metric_col]],
          fill = Driver_Tier
        )
      ) +
        geom_boxplot(alpha = 0.8, show.legend = FALSE, outlier.alpha = 0.5) +
        labs(
          title = paste(if (metric_col == "Podium_Rate") "Podium Rate" else "Win Rate", "Distribution Across Driver Tiers"),
          subtitle = paste0("Drivers with metric > 0 (n = ", nrow(rate_df), ")"),
          x = "Driver Tier",
          y = metric_label
        ) +
        theme_minimal(base_size = 13)

      if (isTRUE(input$show_points)) {
        p <- p + geom_jitter(width = 0.15, alpha = 0.45, size = 1.8, show.legend = FALSE)
      }
      p

    } else if (input$graph_choice == "5. Evolution by Decade") {
      dec_df <- filtered_decades()
      validate(
        need(
          nrow(dec_df) >= 2,
          "Please select a range of at least two decades to visualize the trend over time."
        )
      )

      metric_col <- input$decade_metric
      metric_label <- switch(
        metric_col,
        "Avg_Points_Start" = "Average Points per Start",
        "Avg_Race_Starts" = "Average Race Starts per Driver",
        "Total_Wins" = "Total Race Wins"
      )

      ggplot(dec_df, aes(x = Decade, y = .data[[metric_col]])) +
        geom_line(color = "darkgreen", linewidth = 1.2) +
        geom_point(color = "darkgreen", size = 3.2) +
        geom_text(aes(label = .data[[metric_col]]), vjust = -1.0, size = 3.6) +
        scale_x_continuous(breaks = dec_df$Decade) +
        scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
        labs(
          title = paste("Evolution of", metric_label, "by Decade"),
          subtitle = paste0("Decades ", min(dec_df$Decade), "–", max(dec_df$Decade)),
          x = "Decade",
          y = metric_label
        ) +
        theme_minimal(base_size = 13)
    }
  })

  # Hover inspector for Scatter Plot (Graph 2)
  output$hover_info <- renderUI({
    if (input$graph_choice != "2. Race Starts vs. Performance") return(NULL)
    req(input$plot_hover)

    df <- filtered_drivers()
    pts <- nearPoints(
      df,
      input$plot_hover,
      xvar = "Race_Starts",
      yvar = input$scatter_y,
      threshold = 12,
      maxpoints = 1
    )

    if (nrow(pts) == 0) {
      return(tags$div(
        class = "text-muted small mt-2",
        "Tip: Move your cursor over any dot to view that driver's career profile."
      ))
    }

    tags$div(
      class = "alert alert-light border mt-2 mb-0 py-2 px-3 small",
      tags$strong(pts$Driver), " (", pts$Nationality, ", ", pts$Decade, "s) — ",
      "Tier: ", as.character(pts$Driver_Tier), " | ",
      "Starts: ", pts$Race_Starts, " | ",
      "Wins: ", pts$Race_Wins, " | ",
      "Podiums: ", pts$Podiums, " | ",
      "Points: ", pts$Points, " | ",
      "Titles: ", pts$Championships
    )
  })

  # Dynamic interpretation text
  output$graph_interpretation <- renderUI({
    df <- filtered_drivers()
    if (nrow(df) == 0) return(tags$p("Adjust filters to see interpretation."))

    if (input$graph_choice == "1. Career Length (Years Active)") {
      med_y <- median(df$Years_Active, na.rm = TRUE)
      avg_y <- round(mean(df$Years_Active, na.rm = TRUE), 1)
      max_row <- df %>% slice_max(Years_Active, n = 1, with_ties = FALSE)
      tags$p(
        paste0(
          "Most F1 drivers have relatively short careers. In the current selection (",
          nrow(df), " drivers), the median career lasts ", med_y,
          " year(s) (mean: ", avg_y, " years), while the longest career belongs to ",
          max_row$Driver, " (", max_row$Years_Active, " seasons)."
        )
      )

    } else if (input$graph_choice == "2. Race Starts vs. Performance") {
      y_vals <- df[[input$scatter_y]]
      r_val <- if (nrow(df) >= 2 && sd(df$Race_Starts) > 0 && sd(y_vals) > 0) {
        round(cor(df$Race_Starts, y_vals, use = "complete.obs"), 3)
      } else {
        NA
      }
      r_text <- if (!is.na(r_val)) paste0(" Pearson correlation r = ", r_val, ".") else ""
      tags$p(
        paste0(
          "There is a strong positive relationship between race experience and career achievements, driven mainly by World Champions and Race Winners.",
          r_text
        )
      )

    } else if (input$graph_choice == "3. Top Nationalities by Wins") {
      nat_top <- df %>%
        group_by(Nationality) %>%
        summarise(Total_Wins = sum(Race_Wins, na.rm = TRUE), .groups = "drop") %>%
        filter(Total_Wins > 0) %>%
        arrange(desc(Total_Wins))
      if (nrow(nat_top) == 0) {
        tags$p("No race wins recorded in the current selection.")
      } else {
        leader <- nat_top[1, ]
        share <- round(100 * leader$Total_Wins / sum(nat_top$Total_Wins), 1)
        tags$p(
          paste0(
            "Historical race victories are heavily concentrated in a few countries. In this selection, ",
            leader$Nationality, " leads with ", leader$Total_Wins, " wins (", share,
            "% of the ", sum(nat_top$Total_Wins), " total wins across ", nrow(nat_top), " winning nationalities)."
          )
        )
      }

    } else if (input$graph_choice == "4. Efficiency Rate by Driver Tier") {
      metric_col <- input$rate_metric
      rate_df <- df %>% filter(.data[[metric_col]] > 0)
      if (nrow(rate_df) == 0) {
        tags$p("No drivers with a positive rate in the current selection.")
      } else {
        tier_meds <- rate_df %>%
          group_by(Driver_Tier) %>%
          summarise(Med = round(median(.data[[metric_col]], na.rm = TRUE), 3), .groups = "drop") %>%
          arrange(desc(Med))
        tags$p(
          paste0(
            "Controlling for career length, higher tiers show substantially stronger consistency. In the current selection, ",
            tier_meds$Driver_Tier[1], " achieves the highest median (", tier_meds$Med[1], ")."
          )
        )
      }

    } else if (input$graph_choice == "5. Evolution by Decade") {
      dec_df <- filtered_decades()
      if (nrow(dec_df) < 2) {
        tags$p("Select at least two decades to evaluate the historical evolution.")
      } else {
        metric_col <- input$decade_metric
        first_v <- dec_df[[metric_col]][1]
        last_v <- dec_df[[metric_col]][nrow(dec_df)]
        tags$p(
          paste0(
            "Between the ", dec_df$Decade[1], "s and the ", dec_df$Decade[nrow(dec_df)],
            "s, this metric moved from ", first_v, " to ", last_v,
            ". Modern surges in points per start reflect FIA scoring system reforms and longer seasons."
          )
        )
      }
    }
  })

  # Searchable filtered data table
  output$drivers_table <- renderTable({
    df <- filtered_drivers()
    search_txt <- trimws(input$driver_search)
    if (nzchar(search_txt)) {
      df <- df %>%
        filter(
          str_detect(tolower(Driver), fixed(tolower(search_txt))) |
            str_detect(tolower(Nationality), fixed(tolower(search_txt)))
        )
    }

    df %>%
      transmute(
        Driver,
        Nationality,
        Decade = as.integer(Decade),
        Tier = Driver_Tier,
        Years = as.integer(Years_Active),
        Starts = as.integer(Race_Starts),
        Wins = as.integer(Race_Wins),
        Podiums = as.integer(Podiums),
        Points,
        Titles = as.integer(Championships)
      ) %>%
      head(50)
  }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "s", width = "100%")
}

shinyApp(ui = ui, server = server)
