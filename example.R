library(shiny)

ui <- fluidPage(
  # Add custom CSS for the larger infobox
  tags$head(
    tags$style(HTML("
      .info-box {
        background-color: #f0f8ff;
        border: 1px solid #ddd;
        padding: 30px;
        border-radius: 10px;
        text-align: center;
        box-shadow: 0 2px 5px rgba(0,0,0,0.1);
        margin-bottom: 20px;
      }
      .info-box h4 {
        margin-top: 0;
        font-size: 28px;
        color: #333;
      }
      .info-box p {
        font-size: 18px;
      }
      .info-case {
        margin-bottom: 15px;
      }
    "))
  ),
  
  # Main layout
  fluidRow(
    column(
      width = 12,  # Full width on smaller screens
      class = "col-md-8 col-lg-6",  # Adjust to medium/large screen size
      div(class = "info-box",  # Big info box that contains both types of information
          div(class = "info-case",
              h4("General Information"),
              p("This is general information that provides an overview of the topic.")
          ),
          div(class = "info-case",
              h4("Detailed Information"),
              p("This is detailed information that goes into more depth about the subject, including data and analysis.")
          )
      )
    )
  )
)



server <- function(input, output, session) {
  # No server-side logic needed for this static content example.
}

# Run the application 
shinyApp(ui = ui
         
         , server = server)
S