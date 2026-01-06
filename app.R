


library(shiny)
library(dplyr)
library(tidyr)
library(ggplot2)


data <- read.csv("dates.csv", stringsAsFactors = FALSE)  %>%
  rename(
    country = Country,
    year = Year
  )



ui <- fluidPage(
  
  tags$head(
    tags$style(HTML("
      .irs--shiny .irs-bar {
        background: #FF6F91;
        border-top: 1px solid #FF6F91;
        border-bottom: 1px solid #FF6F91;
      }
      .irs--shiny .irs-single {
        background: #FF6F91;
      }
      .irs--shiny .irs-handle > i:first-child {
        background: #FF6F91;
      }
    "))
  ),
  
  titlePanel("Age When Moving Out (2000–2024)"),
  
  plotOutput("age_plot", height = "600px"),
  
  fluidRow(
    column(
      width = 8,
      offset = 2,
      div(
        class = "slider-wrapper",
        sliderInput(
          "year",
          "Select year:",
          min = min(data$year),
          max = max(data$year),
          value = min(data$year),
          step = 1,
          sep = "",
          animate = animationOptions(interval = 1000),
          width = "100%"
        )
      )
    )
  )
)



server <- function(input, output) {
  
  output$age_plot <- renderPlot({
    
    # Filter by selected year
    data_year <- data %>%
      filter(year == input$year) %>%
      arrange(desc(Average))
    
    # Convert to long format
    data_long <- data_year %>%
      pivot_longer(
        cols = c(Women, Men, Average),
        names_to = "type",
        values_to = "value"
      )
    
    shapes <- c(
      "Women" = 16,
      "Men" = 16,
      "Average" = 8
    )
    
    ggplot(
      data_long,
      aes(
        x = reorder(country, value),
        y = value,
        color = type,
        shape = type
      )
    ) +
      geom_point(size = 3) +
      scale_color_manual(
        values = c(
          "Women" = "#FF6F91",
          "Men" = "lightblue",
          "Average" = "lightcoral"
        )
      ) +
      scale_shape_manual(values = shapes) +
      labs(
        title = paste("Year:", input$year),
        x = "",
        y = "Age When Moving Out"
      ) +
      theme_minimal(base_size = 15) +
      theme(
        panel.background = element_rect(fill = "white"),
        plot.background = element_rect(fill = "white"),
        axis.text.x = element_text(
          angle = 90,
          hjust = 1,
          vjust = 0.5,
          size = 10,
          family = "serif"
        ),
        axis.text.y = element_text(size = 10, family = "serif"),
        legend.position = "right",
        legend.title = element_blank()
      ) +
      scale_y_continuous(breaks = seq(15, 45, by = 2)) +
      coord_cartesian(clip = "off")
    
  })
}


shinyApp(ui = ui, server = server)


