library(shiny)
library(shinyWidgets)
library(ggiraph)
library(ggplot2)
library(dplyr)
library(lubridate)
library(reactable)

addResourcePath("my_images", "images/")

# 1. Source plotting functions
files <- list.files("R", full.names = TRUE)
for (f in files) {
  source(f, local = TRUE, encoding = "UTF-8")
}

# 2. Load clean data
github_url <- "https://raw.githubusercontent.com/mickwelli/daly-waters-rainfall/main/data/Rain_DW.rds"

tmp <- tempfile(fileext = ".rds")
download.file(github_url, tmp, mode = "wb", quiet = TRUE)

df <- readRDS(tmp) %>%
  mutate(
    Date = as.Date(Date),
    Rain = as.numeric(Rain),
    FY_Year = if_else(Month >= 7, Year + 1, Year),
    FY_Label = paste0(FY_Year - 1, "–", substr(FY_Year, 3, 4))
  )

# Ordered lookup table mapping each label to its numeric financial year
fy_lookup <- df %>%
  distinct(FY_Year, FY_Label) %>%
  arrange(FY_Year)

# --- UI Section ---
ui <- fluidPage(
  titlePanel("Daly Waters Rainfall Dashboard"),

  sidebarLayout(
    sidebarPanel(
      sliderTextInput(
        inputId = "yearRange",
        label = "Financial Year Range:",
        choices = fy_lookup$FY_Label,
        selected = c(
          fy_lookup$FY_Label[1],
          fy_lookup$FY_Label[nrow(fy_lookup)]
        ),
        grid = FALSE,
        dragRange = TRUE
      ),
      hr(),
      p("The slider filters both the annual totals and the anomalies simultaneously.")
    ),

    mainPanel(
      tabsetPanel(
        tabPanel("About & README",
                 fluidRow(
                   column(8, offset = 2,
                          br(),
                          h2("Daly Waters Rainfall Analysis (1889–present)"),
                          p("This dashboard provides a visual history of rainfall recorded at Daly Waters, Northern Territory."),

                          hr(),
                          p("Financial year rainfall (July to June) has been used in this dashboard because
                            almost all rain falls during the 'wet season' from late October to April. Aggregating by
                            financial year therefore captures seasonal totals."),
                          hr(),
                          h4("How to use this Dashboard:"),
                          tags$ul(
                            tags$li(strong("Slider:"), " Use the sidebar to filter the date range for all charts and tables."),
                            tags$li(strong("Interactive Plots:"), " Hover over bars and lines to see specific Financial Year (July-June) totals."),
                            tags$li(strong("Anomalies:"), " View departures from the long-term mean (Blue = Wet, Red = Dry)."),
                            tags$li(strong("Rainy Days:"), " Rank years by the frequency of rainy days in the final tab.")
                          ),

                          hr(),

                          h4("Data Sources"),
                          p("Data has been sourced from patched data from the ",
                            tags$a(href = "https://www.longpaddock.qld.gov.au/silo/",
                                   "SILO climate database", target = "_blank"),
                            "which is derived from BOM weather stations:
                            'The Patched Point Data system is constructed from
                            observational data obtained from the Bureau of
                            Meteorology and other suppliers'."),
                          br(),
                          p("Rainfall has been recorded for Daly Waters at two weather stations:
                            the township (ID: 014618) and airstrip (ID: 014626).
                            Data availability for each station is shown below."),
                          tags$figure(
                            style = "text-align: center;",
                            img(src = "my_images/DW_town_dataavail.png",
                                width = "100%",
                                style = "border-radius: 10px; border: 1px solid #ddd;"),
                            tags$figcaption(
                              style = "margin-top: 10px; font-style: italic; color: #555; font-size: 0.9em;",
                              "Figure 1: Rainfall data availability at Daly Waters township station (014618)."
                            )
                          ),
                          tags$figure(
                            style = "text-align: center;",
                            img(src = "my_images/DW_air_dataavail.png",
                                width = "100%",
                                style = "border-radius: 10px; border: 1px solid #ddd;"),
                            tags$figcaption(
                              style = "margin-top: 10px; font-style: italic; color: #555; font-size: 0.9em;",
                              "Figure 2: Rainfall data availability at Daly Waters airstrip station (014626)."
                            )
                          ),
                          p("Based on the availablility above, four periods were combined:"),
                          tags$ul(
                            tags$li(strong("1889 - 1960:"), "Township"),
                            tags$li(strong("1960 - 1970:"), "Airstrip"),
                            tags$li(strong("1970 - 2000:"), "Township"),
                            tags$li(strong("2000 - current:"), "Airstrip")
                          ),
                          br(), br(),
                          br()
                   )
                 )
        ),
        tabPanel("Seasonal Accumulation", girafeOutput("cumPlot")),

        tabPanel("Annual Totals",
                 fluidRow(
                   column(12,
                          br(),
                          h4("Financial year rainfall totals"),
                          p("Adjusting the slidebar updates the standardised anomaly and median calculations, showing
                            that the median annual rainfall (mm) value generally increases over time."),
                          girafeOutput("totalBarPlot", width = "100%", height = "auto"),
                          hr(),
                          girafeOutput("anomalyPlot", width = "100%", height = "auto")
                   )
                 )
        ),
        tabPanel("Rainy Days",
                 br(),
                 fluidRow(
                   column(10, offset = 1,
                          h4("Rainy Days Ranking"),
                          p("Years ranked by the frequency of rainy days (>0mm). Click the 'Rainy Days'
                          column to change between sorting by ascending/descending order."),
                          br(),
                          p("Any column can be used to rank data in ascending/descending order."),
                          br(),
                          reactableOutput("daysTable")
                   )
                 )
        )
      )
    )
  )
)

# --- Server Section ---
server <- function(input, output) {

  # Convert selected FY_Label bounds back to numeric FY_Year bounds
  selected_fy_years <- reactive({
    req(input$yearRange)
    start_fy <- fy_lookup$FY_Year[match(input$yearRange[1], fy_lookup$FY_Label)]
    end_fy   <- fy_lookup$FY_Year[match(input$yearRange[2], fy_lookup$FY_Label)]
    c(start_fy, end_fy)
  })

  # Reactive data subset based on the slider
  filtered_df <- reactive({
    yrs <- selected_fy_years()
    df %>%
      filter(FY_Year >= yrs[1],
             FY_Year <= yrs[2])
  })

  # Current Australian financial year (end-year convention: July 2026 - June 2027 -> 2027)
  current_fy <- reactive({
    today <- Sys.Date()
    yr <- lubridate::year(today)
    mo <- lubridate::month(today)
    if (mo >= 7) yr + 1 else yr
  })

  # 1. Total Bar Plot (Top)
  output$totalBarPlot <- renderGirafe({
    create_bar_plot(filtered_df())
  })

  # 2. Anomaly Plot (Bottom)
  output$anomalyPlot <- renderGirafe({
    create_anomaly_plot(filtered_df())
  })

  # 3. Cumulative Plot
  output$cumPlot <- renderGirafe({
    create_cum_plot(filtered_df(), highlight_fy_year = current_fy())
  })

  # 4. Reactable
  output$daysTable <- renderReactable({
    create_rainy_days_table(filtered_df())
  })
}

# Run the App
shinyApp(ui = ui, server = server)
