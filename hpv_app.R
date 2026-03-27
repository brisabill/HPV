library(shiny)
library(data.table)
library(dplyr)
library(ggplot2)
library(scales)

coverage_uf_age_sex <- readRDS("data/coverage_uf_age_sex.rds")
br_states <- readRDS("data/br_states.rds")
br_states$code_state <- sprintf("%02d", as.numeric(br_states$code_state))

ui <- fluidPage(
  titlePanel("HPV Vaccination Coverage Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("sex", "Sex:",
                  choices = c("All", "Male", "Female")),
      
      sliderInput("age", "Age range:",
                  min = 0, max = 80, value = c(9, 14)),
      
      selectInput("year", "Year:",
                  choices = sort(unique(coverage_uf_age_sex$ano))),
      
      radioButtons("view", "View:",
                   choices = c("Table", "Map"))
    ),
    
    mainPanel(
      conditionalPanel("input.view == 'Table'", tableOutput("table_output")),
      conditionalPanel("input.view == 'Map'", plotOutput("map_output", height = "600px"))
    )
  )
)

server <- function(input, output, session) {
  
  filtered_data <- reactive({
    dt <- copy(coverage_uf_age_sex)
    
    # Year
    dt <- dt[ano == input$year]
    
    # Sex
    if (input$sex == "Male") dt <- dt[sexo == 1]
    if (input$sex == "Female") dt <- dt[sexo == 2]
    
    # Age range
    dt <- dt[idade >= input$age[1] & idade <= input$age[2]]
    
    # Re-aggregate to UF
    dt <- dt[, .(
      vaccinated = sum(vaccinated),
      population = sum(population)
    ), by = .(uf, ano)]
    
    dt[, coverage_pct := vaccinated / population * 100]
    dt
  })
  
  output$table_output <- renderTable({
    filtered_data()[, .(
      UF = uf,
      Year = ano,
      Vaccinated = vaccinated,
      Population = population,
      Coverage = sprintf("%.2f%%", coverage_pct)
    )]
  })
  
  output$map_output <- renderPlot({
    map_dt <- filtered_data()
    
    map_merged <- br_states |>
      left_join(map_dt, by = c("code_state" = "uf"))
    
    ggplot(map_merged) +
      geom_sf(aes(fill = coverage_pct), color = "white") +
      scale_fill_gradient(low = "#F7C6D0", high = "#6EC6C1",
                          labels = percent_format(scale = 1)) +
      labs(
        title = paste("HPV Coverage in", input$year),
        subtitle = paste("Ages", input$age[1], "to", input$age[2]),
        fill = "Coverage (%)"
      ) +
      theme_minimal()
  })
}

shinyApp(ui, server)
