# Pathogens 2019
library(shiny)
library(shinycssloaders)
library(shinythemes)
library(ggplot2)
library(maps)

source("data-preparation.R", local = TRUE)
estimates <- read_pathogen_estimates("data/pathogens.RData")
locations <- unique(estimates[c("location_id", "location_name")])
repeated <- duplicated(locations$location_name) | duplicated(locations$location_name, fromLast = TRUE)
locations$label <- locations$location_name
locations$label[repeated] <- paste0(locations$label[repeated], " (", locations$location_id[repeated], ")")
locations <- locations[order(locations$label), ]
Country <- setNames(as.character(locations$location_id), locations$label)
world <- map_data("world")

######## ######## ######## ######## ######## ######## ######## ########

button_color_css <- "#Search{
/* Change the background color of the update button
to blue. */
background: pink;

/* Change the text size to 15 pixels. */
font-size: 15px;
}"

# Define UI
ui <- fluidPage(
  navbarPage("Measure infections", theme = shinytheme("lumen"),
    tabPanel("Pathogens and Infections", fluid = TRUE, icon = icon("viruses"),
             tags$style(button_color_css),
             sidebarLayout(
               sidebarPanel(
                 titlePanel("Pathogens finder"),
                 selectInput(inputId = "CountryFinder",
                             label = "Select Country:",
                             choices = Country,
                             selected = unname(Country["Italy"]),
                             width = "220px"
                 ),
                 helpText("Select a country, a measure and one or more infectious syndromes, then click Search."),
                 hr(),
                 titlePanel("Select a scenario"),
                 fluidRow(column(3,
                                 radioButtons(inputId = "measure_name",
                                              label = "Select Measure:",
                                              choices = c("Deaths" = "Deaths", "YLLs" = "YLLs"),
                                              selected = "Deaths")
                                 ),
                          column(6, offset = 2,
                                 # Select which infectious syndrome to plot
                                 checkboxGroupInput(inputId = "infectious_syndrome",
                                                    label = "Select Syndrome:",
                                                    choices = c("All infectious syndromes" ="All infectious syndromes",
                                                                "Bacterial" = "Bacterial infections of the skin and subcutaneous systems",
                                                                "Bloodstream" = "Bloodstream infections",
                                                                "Diarrhoea" = "Diarrhoea",
                                                                "Cardiac" = "Endocarditis and other cardiac infections",
                                                                "Organs" = "Infections of bones, joints, and related organs",
                                                                "Lower respiratory" = "Lower respiratory infections and all related infections in the thorax",
                                                                "Central nervous system" = "Meningitis and other bacterial central nervous system infections",
                                                                "Intra-abdominal" = "Peritoneal and intra-abdominal infections",
                                                                "Infective fever" = "Typhoid fever, paratyphoid fever, and invasive non-typhoidal Salmonella",
                                                                "Urinary" = "Urinary tract infections and pyelonephritis"),
                                                    selected = "Bloodstream infections")
                          )

                 ),
                 actionButton(inputId = "Search", label = "Search"),
                 br(), br(),
                 checkboxInput("show_count", "Use all-age counts", value = FALSE),
                 downloadButton("download", "Download filtered CSV"),
               ),
               mainPanel(
                 withSpinner(plotOutput(outputId = "mapplotFinder")),
                 withSpinner(plotOutput(outputId = "barplotFinder", height = "auto")),
                 p("The chart shows up to 10 pathogens per syndrome, with 95% uncertainty intervals. Counts and age-standardised rates are shown separately."),
                 p("Source: Institute for Health Metrics and Evaluation. Used with permission. All rights reserved.")
                 ),
             )

    ),
    navbarMenu("More", icon = icon("info-circle"),
               tabPanel(
                 "About", fluid = TRUE,
                 fluidRow(
                   column(6,
                          #br(),
                          h4(p("About the App")),
                          h5(p("This is officially the final project for the 9th course of the JHU Data Science specialization: Shiny Application and Reproducible Pitch.")),
                          br(),
                          h5(p("This App is intended to facilitate useful comparisons between pathogens found in specific Infectious Syndrome, at specific location, and provide health information at age standardized level.")),
                          br(),
                          h5(p("Data for making this app is from the ", a("IHME website",href = "https://ghdx.healthdata.org/"), "at:", a("https://ghdx.healthdata.org/record/ihme-data/global-mortality-33-bacterial-pathogens-estimates-2019",href = "https://ghdx.healthdata.org/record/ihme-data/global-mortality-33-bacterial-pathogens-estimates-2019"))),
                          h5(p("Researchers at IHME and the University of Oxford produced estimates of deaths and years of life lost (YLLs) associated with bacterial infections caused by 33 pathogens across 204 locations in 2019.")),
                          br(),
                          h5(p("Further information: ", a("fede.gazzelloni@gmail.com",href ="fede.gazzelloni@gmail.com"),"."),
                             p("The source code and the presentation for this Shiny app is available ", a("on github", href = "https://github.com/fgazzelloni/Course_Project9_Shiny_App"), "."),
                             )

                          #hr(),

                   ),
                   column(6,
                          h4(p("About the Author")),
                          h5(p("Federica Gazzelloni is a Statistician and an Actuary. She is the author of the", a("oregonfrogs package", href = "https://github.com/fgazzelloni/oregonfrogs"), "made for modeling with spatial and categorical data in the R environment."),
                             p("For more info about Federica's work as ", a("Data Scientist", href = 'https://federicagazzelloni.netlify.app'), "."),
                          ),
                          HTML('<img src="profile_pic.png", height="200px"'),
                          br()
                   )
                 )
               )
               )
  )
)

server <- function(input, output, session) {
  selection <- eventReactive(input$Search, {
    req(input$CountryFinder, input$measure_name)
    list(location = input$CountryFinder, measure = input$measure_name,
         syndromes = input$infectious_syndrome,
         metric = if (isTRUE(input$show_count)) "number" else "rate")
  }, ignoreNULL = FALSE)

  selected <- reactive({
    values <- selection()
    measure <- if (values$measure == "YLLs") "YLLs (Years of Life Lost)" else values$measure
    keep <- estimates$location_id == values$location & estimates$measure_name == measure &
      estimates$display_metric == values$metric &
      estimates$infectious_syndrome %in% values$syndromes
    data <- estimates[keep, , drop = FALSE]
    is_rate <- values$metric == "rate"
    if (is_rate) {
      # The source stores rates per person. Convert the estimate and interval together.
      rate_columns <- c("val", "lower", "upper")
      data[rate_columns] <- lapply(data[rate_columns], function(value) value * 100000)
    }
    data$unit <- rep(if (is_rate) "per 100,000 population" else "all-age count", nrow(data))
    data
  })

  output$mapplotFinder <- renderPlot({
    label <- locations$location_name[match(selection()$location, locations$location_id)]
    aliases <- c("United States of America" = "USA", "United Kingdom" = "UK",
                 "Russian Federation" = "Russia", "Viet Nam" = "Vietnam",
                 "Iran (Islamic Republic of)" = "Iran", "United Republic of Tanzania" = "Tanzania")
    region <- if (label %in% names(aliases)) unname(aliases[label]) else label
    boundary <- world[world$region == region, ]
    validate(need(nrow(boundary) > 0, paste("A map outline is unavailable for", label)))
    point <- data.frame(
      long = mean(range(boundary$long)), lat = mean(range(boundary$lat)), label = label
    )
    ggplot(boundary, aes(long, lat)) +
      geom_polygon(aes(group = group), color = "pink", fill = "grey") +
      geom_point(data = point) +
      ggrepel::geom_text_repel(data = point, aes(label = label)) +
      coord_quickmap() +
      theme_void()
  })

  output$barplotFinder <- renderPlot({
    data <- selected()
    validate(need(nrow(data) > 0, "No source estimates for this selection. Select an infectious syndrome and click Search."))
    by_syndrome <- split(data, data$infectious_syndrome)
    top <- do.call(rbind, lapply(by_syndrome, function(rows) {
      head(rows[order(-rows$val, rows$pathogen), ], 10)
    }))
    top$key <- paste(top$pathogen, top$infectious_syndrome, sep = " | ")
    top$key <- factor(top$key, levels = top$key[order(top$val, top$key)])
    units <- if (selection()$metric == "number") "All-age number" else "Age-standardised rate per 100,000"
    chart <- ggplot(top, aes(val, key, fill = infectious_syndrome)) +
      geom_col(width = 0.68) +
      geom_errorbar(aes(xmin = lower, xmax = upper), orientation = "y", width = 0.25) +
      scale_fill_brewer(palette = "Set3") +
      scale_y_discrete(labels = function(labels) sub(" [|] .*", "", labels)) +
      labs(title = "Pathogens by Infectious Syndromes",
           x = units, y = "Pathogens", fill = "Infectious Syndrome")
    if (length(by_syndrome) > 1L) {
      chart <- chart + facet_wrap(~infectious_syndrome, scales = "free_y", ncol = 1) +
        theme(legend.position = "none")
    }
    chart
  }, height = function() 390 * max(1L, length(unique(selected()$infectious_syndrome))))

  output$download <- downloadHandler(
    filename = function() "gbd-2019-pathogen-estimates.csv",
    content = function(file) write.csv(selected(), file, row.names = FALSE, na = "")
  )
}

shinyApp(ui, server)
