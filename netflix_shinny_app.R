library(shiny)
library(tidyverse)

load_data <- function(){
  read.csv("https://raw.githubusercontent.com/hazel-mittal/netflix_shiny_project/refs/heads/main/netflix_titles.csv") |>
    separate_rows(country, sep=", ") |>
    separate_rows(listed_in, sep=", ") |>
    mutate(
      country = trimws(country),
      listed_in = trimws(listed_in),
      release_year = as.numeric(release_year)
    ) |>
    filter(country != "")
}

make_year_plot <- function(df){
  year_counts <- df |>
    group_by(release_year) |>
    summarise(count = n(), .groups = "drop")
  
  # Check if the dataset is empty
  if(nrow(year_counts) == 0){
    ggplot() +
      labs(title = "Content Released Over Time",
           x = "Release Year",
           y = "Number of Titles") +
      annotate("text", x = 0, y = 0, label = "No data for selected filters") +
      theme_minimal()
  } else {
    ggplot(year_counts, aes(x = release_year, y = count)) +
      geom_line(linewidth = 1.2, color = "steelblue") +
      geom_point(color = "steelblue") +
      scale_x_continuous(
        breaks = seq(min(year_counts$release_year),
                     max(year_counts$release_year),
                     by = 1),
        labels = function(x) round(x)
      ) +
      labs(title = "Content Released Over Time",
           x = "Release Year",
           y = "Number of Titles") +
      theme_minimal()
  }
}

make_genre_plot <- function(df){
  if(nrow(df) == 0){
    ggplot() +
      labs(title="Top Genres", x="Genre", y="Number of Titles") +
      annotate("text", x=0, y=0, label="No data for selected filters") +
      theme_minimal()
  } else {
    df |>
      count(listed_in, sort=TRUE) |>
      head(10) |>
      ggplot(aes(reorder(listed_in,n), n)) +
      geom_col() +
      coord_flip() +
      labs(title="Top Genres",
           x="Genre",
           y="Number of Titles") +
      theme_minimal()
  }
}


ui <- fluidPage(
  titlePanel("Netflix Content Explorer"),
  
  sidebarLayout(
    sidebarPanel(
      helpText("Explore Netflix titles by country, year, and content type."),
      
      selectInput("country",
                  "Select Country",
                  choices = NULL),
      
      sliderInput("year",
                  "Release Year Range",
                  min = 1925,
                  max = 2021,
                  value = c(2000,2021)),
      
      checkboxGroupInput("type",
                         "Content Type",
                         choices = c("Movie","TV Show"),
                         selected = c("Movie","TV Show"))
    ),
    
    mainPanel(
      plotOutput("yearPlot", height = "300px"),
      br(),
      plotOutput("genrePlot", height = "300px"),
      br(),
      textOutput("summary")
    )
  )
)

server <- function(input, output, session){
  
  data <- load_data()
  
  # country dropdown
  updateSelectInput(session,
                    "country",
                    choices = sort(unique(na.omit(data$country))))
  
  # dynamic type selector
  observeEvent(input$country,{
    available <- data |>
      filter(country == input$country) |>
      pull(type) |>
      unique()
    
    updateCheckboxGroupInput(session,
                             "type",
                             choices = available,
                             selected = available)
  })
  
  # reactive dataset
  filtered <- reactive({
    req(input$country)
    
    data |>
      filter(country == input$country,
             release_year >= input$year[1],
             release_year <= input$year[2],
             type %in% input$type)
  })
  
  # plots
  output$yearPlot <- renderPlot({
    make_year_plot(filtered())
  })
  
  output$genrePlot <- renderPlot({
    make_genre_plot(filtered())
  })
  
  # summary text
  output$summary <- renderText({
    paste(
      "Titles:", nrow(filtered()),
      "| Unique Genres:", length(unique(filtered()$listed_in)),
      "| Year Range:", paste(range(filtered()$release_year), collapse=" - ")
    )
  })
}

shinyApp(ui, server)