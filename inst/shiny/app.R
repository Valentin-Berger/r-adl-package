# Application Shiny du package adlR (issue #6)
library(shiny)

ui <- fluidPage(
  titlePanel("adlR - Linear Discriminant Analysis"),
  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Data file (CSV / TXT)",
                accept = c(".csv", ".txt", ".tsv")),
      radioButtons("sep", "Separator",
                   choices = c(Tab = "\t", Semicolon = ";", Comma = ","),
                   selected = "\t"),
      checkboxInput("header", "First row contains variable names", TRUE)
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Data",
                 verbatimTextOutput("data_info"),
                 tableOutput("data_head"))
      )
    )
  )
)

server <- function(input, output, session) {
  data <- reactive({
    req(input$file)
    read.table(input$file$datapath, sep = input$sep, header = input$header,
               stringsAsFactors = TRUE, check.names = FALSE)
  })
  
  output$data_info <- renderPrint({
    d <- data()
    cat(nrow(d), "observations,", ncol(d), "variables\n\n")
    str(d)
  })
  
  output$data_head <- renderTable(head(data(), 10))
}

shinyApp(ui, server)