library(shiny)
library(dplyr)
library(ggplot2)
library(viridis)
library(scales)

ui <- fluidPage(
  
  titlePanel("Election 2016 & 2019"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("pointSize",
                  "Point Size:",
                  min = 1,
                  max = 8,
                  value = 2)   # default
    ),
    
    mainPanel(
      h3("2019 Election"),
      plotOutput("plot2019"),
      br(), br(),
      h3("2016 Election"),
      plotOutput("plot2016")
    )
  )
)


server <- function(input, output, session) {
  
 df_removed_rows8_12_13 <- df_removed_rows8_12_13 %>%
    mutate(across(where(~ is.character(.) | is.factor(.)), 
                  ~ as.numeric(trimws(as.character(.))), 
                  .names = "clean_{.col}"))

  output$plot2019 <- renderPlot({
    
    my_data %>% 
      ggplot(aes(x = SEATS.2019,
                 y = VOTES.2019,
                 color = CANDIDATES.2019)) +
      geom_point(size = input$pointSize, position = "jitter") +
      scale_color_viridis_d(option = "magma", direction = -1) +
      scale_y_continuous(limits = c(0, 8000000),
                         labels = scales::label_number()) +
      labs(x = "Seats",
           y = "Votes",
           title = "2019 Election")
  })
  
  # ----------- 2016 Plot -------------
  output$plot2016 <- renderPlot({
    
    
    df_removed_rows8_12_13 %>% 
      ggplot(aes(x = clean_SEATS.2016,
                 y = clean_VOTES.2016,
                 color = CANDIDATES.2016)) +
      geom_point(size = input$pointSize, position = "jitter") +
      scale_color_viridis_d(option = "magma", direction = -1) +
      scale_y_continuous(limits = c(0, 8000000),
                         labels = scales::label_number()) +
      labs(x = "Seats",
           y = "Votes",
           title = "2016 Election")
  })
  
}


shinyApp(ui = ui, server = server)
