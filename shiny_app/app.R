
library(shiny)
library(dplyr)
library(ggplot2)
library(DT)
library(scales)
library(randomForest)


data_path <- "west_midlands_collisions_clean.csv"

collisions <- readr::read_csv(data_path, show_col_types = FALSE) %>%
  mutate(severity_label = factor(severity_label, levels = c("Fatal", "Serious", "Slight")))

severity_colors <- c("Fatal" = "#b91c1c", "Serious" = "#f59e0b", "Slight" = "#2563eb")


rf_model  <- readRDS("rf_model.rds")
log_model <- readRDS("log_model.rds")


ui <- fluidPage(
  titlePanel("West Midlands Road Traffic Collision Severity Dashboard (2023-2025)"),
  tags$p("Source: UK Department for Transport Road Safety Data (STATS19), West Midlands Police area.",
         style = "color:#555; margin-top:-10px;"),

  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Filters"),
      selectInput("year_filter", "Year:",
                  choices = c("All", sort(unique(collisions$year))), selected = "All"),
      selectInput("weather_filter", "Weather:",
                  choices = c("All", sort(unique(collisions$weather_label))), selected = "All"),
      selectInput("roadtype_filter", "Road Type:",
                  choices = c("All", sort(unique(collisions$road_type_label))), selected = "All"),
      selectInput("light_filter", "Light Conditions:",
                  choices = c("All", sort(unique(collisions$light_label))), selected = "All"),
      selectInput("urbanrural_filter", "Area Type:",
                  choices = c("All", sort(unique(collisions$urban_rural_label))), selected = "All"),
      sliderInput("hour_filter", "Hour of day:",
                  min = 0, max = 23, value = c(0, 23)),
      hr(),
      helpText("Filter the dashboard to explore how collision severity varies",
               "by weather, road type, lighting, area and time of day.")
    ),

    mainPanel(
      width = 9,

      fluidRow(
        column(3, wellPanel(h5("Total Collisions"), textOutput("kpi_total"))),
        column(3, wellPanel(h5("Fatal + Serious %"), textOutput("kpi_severe_pct"))),
        column(3, wellPanel(h5("Fatal Collisions"), textOutput("kpi_fatal"))),
        column(3, wellPanel(h5("Avg. Vehicles/Collision"), textOutput("kpi_avg_vehicles")))
      ),

      tabsetPanel(
        tabPanel("Severity Overview", plotOutput("plot_overview", height = "420px")),
        tabPanel("By Weather", plotOutput("plot_weather", height = "420px")),
        tabPanel("By Road Type", plotOutput("plot_roadtype", height = "420px")),
        tabPanel("By Light Conditions", plotOutput("plot_light", height = "420px")),
        tabPanel("By Hour of Day", plotOutput("plot_hour", height = "420px")),
        tabPanel("Monthly Trend", plotOutput("plot_trend", height = "420px")),
        tabPanel("Severity Prediction",
          br(),
          fluidRow(
            column(6,
              h4("Scenario inputs"),
              selectInput("pred_road_type", "Road Type:",
                          choices = c("Dual carriageway", "One way street", "Roundabout",
                                      "Single carriageway", "Slip road", "Unknown"),
                          selected = "Single carriageway"),
              selectInput("pred_light", "Light Conditions:",
                          choices = c("Daylight", "Darkness - lights lit", "Darkness - lights unlit",
                                      "Darkness - no lighting", "Darkness - lighting unknown"),
                          selected = "Daylight"),
              selectInput("pred_weather", "Weather:",
                          choices = c("Fine, no wind", "Raining, no wind", "Snowing, no wind",
                                      "Fine + high winds", "Raining + high winds", "Snowing + high winds",
                                      "Fog or mist", "Other", "Unknown"),
                          selected = "Fine, no wind"),
              selectInput("pred_urban_rural", "Area Type:", choices = c("Urban", "Rural"), selected = "Urban"),
              selectInput("pred_day", "Day of Week:",
                          choices = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"),
                          selected = "Friday"),
              sliderInput("pred_speed", "Speed Limit (mph):", min = 20, max = 70, value = 30, step = 10),
              sliderInput("pred_hour", "Hour of Day:", min = 0, max = 23, value = 17),
              numericInput("pred_vehicles", "Number of Vehicles Involved:", value = 2, min = 1, max = 10),
              sliderInput("pred_young_age", "Youngest Driver Age:", min = 16, max = 90, value = 25),
              sliderInput("pred_old_age", "Oldest Driver Age:", min = 16, max = 95, value = 40),
              checkboxInput("pred_motorcycle", "Motorcycle involved", value = FALSE),
              checkboxInput("pred_pedal", "Pedal cycle involved", value = FALSE),
              checkboxInput("pred_hgv", "HGV or bus involved", value = FALSE),
              actionButton("predict_btn", "Predict Severity Risk", class = "btn-primary")
            ),
            column(6,
              h4("Random Forest prediction (CW2 primary model)"),
              wellPanel(
                h3(textOutput("pred_result")),
                textOutput("pred_prob"),
                plotOutput("pred_gauge", height = "120px")
              ),
              helpText("This model was trained on 2023-2025 West Midlands STATS19 data (Section 5 of the project report).",
                       "It uses collision conditions plus driver age and vehicle type from the STATS19 Vehicles file. It achieved 67.9% accuracy",
                       "and an AUC of 0.651 on held-out test data, with 49.5% recall for Severe collisions after correcting for",
                       "class imbalance via balanced bootstrap sampling. Predictions should",
                       "be treated as a decision-support indicator, not a certain outcome.")
            )
          )
        ),
        tabPanel("Raw Data", DTOutput("data_table"))
      )
    )
  )
)


server <- function(input, output, session) {

  filtered_data <- reactive({
    df <- collisions

    if (input$year_filter != "All") df <- df %>% filter(year == as.numeric(input$year_filter))
    if (input$weather_filter != "All") df <- df %>% filter(weather_label == input$weather_filter)
    if (input$roadtype_filter != "All") df <- df %>% filter(road_type_label == input$roadtype_filter)
    if (input$light_filter != "All") df <- df %>% filter(light_label == input$light_filter)
    if (input$urbanrural_filter != "All") df <- df %>% filter(urban_rural_label == input$urbanrural_filter)
    df <- df %>% filter(hour >= input$hour_filter[1], hour <= input$hour_filter[2])
    df
  })

  output$kpi_total <- renderText({ comma(nrow(filtered_data())) })

  output$kpi_severe_pct <- renderText({
    df <- filtered_data()
    if (nrow(df) == 0) return("N/A")
    paste0(round(100 * mean(df$severity_label %in% c("Fatal", "Serious")), 1), "%")
  })

  output$kpi_fatal <- renderText({
    df <- filtered_data()
    comma(sum(df$severity_label == "Fatal"))
  })

  output$kpi_avg_vehicles <- renderText({
    df <- filtered_data()
    if (nrow(df) == 0) return("N/A")
    round(mean(df$number_of_vehicles), 2)
  })

  output$plot_overview <- renderPlot({
    df <- filtered_data()
    ggplot(df, aes(x = severity_label, fill = severity_label)) +
      geom_bar() +
      geom_text(stat = "count", aes(label = comma(after_stat(count))), vjust = -0.4) +
      scale_fill_manual(values = severity_colors) +
      labs(title = "Collision Severity Distribution", x = NULL, y = "Number of collisions") +
      theme_minimal(base_size = 14) + theme(legend.position = "none")
  })

  output$plot_weather <- renderPlot({
    df <- filtered_data()
    ggplot(df, aes(x = reorder(weather_label, weather_label, length), fill = severity_label)) +
      geom_bar(position = "fill") +
      coord_flip() +
      scale_y_continuous(labels = percent) +
      scale_fill_manual(values = severity_colors) +
      labs(title = "Severity by Weather Condition", x = NULL, y = "Proportion", fill = "Severity") +
      theme_minimal(base_size = 14)
  })

  output$plot_roadtype <- renderPlot({
    df <- filtered_data()
    ggplot(df, aes(x = reorder(road_type_label, road_type_label, length), fill = severity_label)) +
      geom_bar(position = "fill") +
      coord_flip() +
      scale_y_continuous(labels = percent) +
      scale_fill_manual(values = severity_colors) +
      labs(title = "Severity by Road Type", x = NULL, y = "Proportion", fill = "Severity") +
      theme_minimal(base_size = 14)
  })

  output$plot_light <- renderPlot({
    df <- filtered_data()
    ggplot(df, aes(x = reorder(light_label, light_label, length), fill = severity_label)) +
      geom_bar(position = "fill") +
      coord_flip() +
      scale_y_continuous(labels = percent) +
      scale_fill_manual(values = severity_colors) +
      labs(title = "Severity by Light Conditions", x = NULL, y = "Proportion", fill = "Severity") +
      theme_minimal(base_size = 14)
  })

  output$plot_hour <- renderPlot({
    df <- filtered_data()
    ggplot(df %>% filter(!is.na(hour)), aes(x = hour, fill = severity_label)) +
      geom_bar() +
      scale_x_continuous(breaks = 0:23) +
      scale_fill_manual(values = severity_colors) +
      labs(title = "Collisions by Hour of Day", x = "Hour", y = "Number of collisions", fill = "Severity") +
      theme_minimal(base_size = 14)
  })

  output$plot_trend <- renderPlot({
    df <- filtered_data()
    df %>%
      count(month) %>%
      ggplot(aes(x = month, y = n, group = 1)) +
      geom_line(color = "#2563eb", linewidth = 1) +
      geom_point(color = "#2563eb") +
      labs(title = "Monthly Collision Trend", x = NULL, y = "Number of collisions") +
      theme_minimal(base_size = 14) +
      theme(axis.text.x = element_text(angle = 90, hjust = 1, size = 7))
  })

  output$data_table <- renderDT({
    datatable(filtered_data(), options = list(pageLength = 10, scrollX = TRUE))
  })

  pred_input <- eventReactive(input$predict_btn, {
    data.frame(
      road_type_label = factor(input$pred_road_type,
                                levels = c("Dual carriageway", "One way street", "Roundabout",
                                           "Single carriageway", "Slip road", "Unknown")),
      light_label = factor(input$pred_light,
                            levels = c("Darkness - lighting unknown", "Darkness - lights lit",
                                       "Darkness - lights unlit", "Darkness - no lighting", "Daylight")),
      weather_label = factor(input$pred_weather,
                              levels = c("Fine + high winds", "Fine, no wind", "Fog or mist", "Other",
                                         "Raining + high winds", "Raining, no wind",
                                         "Snowing + high winds", "Snowing, no wind", "Unknown")),
      urban_rural_label = factor(input$pred_urban_rural, levels = c("Rural", "Urban")),
      day_label = factor(input$pred_day,
                          levels = c("Friday", "Monday", "Saturday", "Sunday", "Thursday", "Tuesday", "Wednesday")),
      speed_limit = as.numeric(input$pred_speed),
      hour = as.numeric(input$pred_hour),
      number_of_vehicles = as.numeric(input$pred_vehicles),
      youngest_driver_age = as.numeric(min(input$pred_young_age, input$pred_old_age)),
      oldest_driver_age = as.numeric(max(input$pred_young_age, input$pred_old_age)),
      motorcycle_involved = as.integer(input$pred_motorcycle),
      pedal_cycle_involved = as.integer(input$pred_pedal),
      hgv_or_bus_involved = as.integer(input$pred_hgv)
    )
  }, ignoreNULL = FALSE)

  pred_probs <- reactive({
    predict(rf_model, newdata = pred_input(), type = "prob")
  })

  output$pred_result <- renderText({
    probs <- pred_probs()
    pred_class <- colnames(probs)[which.max(probs[1, ])]
    paste0("Predicted outcome: ", pred_class)
  })

  output$pred_prob <- renderText({
    probs <- pred_probs()
    paste0("Model confidence - Severe: ", round(100 * probs[1, "Severe"], 1),
           "%  |  Slight: ", round(100 * probs[1, "Slight"], 1), "%")
  })

  output$pred_gauge <- renderPlot({
    probs <- pred_probs()
    severe_pct <- probs[1, "Severe"]
    df <- data.frame(x = 1, severe_pct = severe_pct)
    ggplot(df, aes(x = x, y = severe_pct)) +
      geom_col(width = 0.6, fill = "#b91c1c") +
      geom_hline(yintercept = 0.5, linetype = "dashed", color = "#555555") +
      coord_flip() +
      scale_y_continuous(limits = c(0, 1), labels = percent) +
      labs(x = NULL, y = "Predicted probability of Severe outcome") +
      theme_minimal(base_size = 13) +
      theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  })
}

shinyApp(ui = ui, server = server)
