# Application Shiny du package adlR (issue #6)
library(shiny)

ui <- fluidPage(
  titlePanel("adlR - Linear Discriminant Analysis"),
  tags$style("pre { white-space: pre; overflow-x: auto; }"),
  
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
                 tableOutput("data_head")),
        tabPanel("Variables",
                 selectInput("target", "Target variable (classes)", choices = NULL),
                 checkboxGroupInput("active", "Explanatory (active) variables",
                                    choices = NULL),
                 checkboxGroupInput("illus", "Illustrative variables",
                                    choices = NULL),
                 verbatimTextOutput("var_info")),
        tabPanel("Model",
                 checkboxInput("standardize", "Standardize numeric variables", FALSE),
                 actionButton("fit", "Fit the model", class = "btn-primary"),
                 hr(),
                 verbatimTextOutput("model_summary"),
                 h4("Global significance (Wilks' Lambda)"),
                 tableOutput("wilks_table"),
                 textOutput("wilks_text"))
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
  
  # Cible par défaut : la première variable catégorielle du fichier
  observeEvent(data(), {
    d <- data()
    cat_cols <- names(d)[vapply(d, is.factor, logical(1))]
    default_target <- if (length(cat_cols) > 0) cat_cols[1] else names(d)[1]
    updateSelectInput(session, "target", choices = names(d),
                      selected = default_target)
  })
  
  # Variables actives : toutes les variables sauf la cible
  observeEvent(input$target, {
    others <- setdiff(names(data()), input$target)
    updateCheckboxGroupInput(session, "active", choices = others,
                             selected = others)
  })
  
  # Variables illustratives : ce qui n'est ni la cible ni actif
  observeEvent(list(input$target, input$active), {
    rest <- setdiff(names(data()), c(input$target, input$active))
    updateCheckboxGroupInput(session, "illus", choices = rest,
                             selected = intersect(input$illus, rest))
  })
  
  output$var_info <- renderPrint({
    req(input$target)
    y <- data()[[input$target]]
    cat("Target:", input$target, "-", nlevels(as.factor(y)), "classes\n")
    print(table(y))
    cat("\nActive variables (", length(input$active), "): ",
        paste(input$active, collapse = ", "), "\n", sep = "")
    cat("Illustrative variables (", length(input$illus), "): ",
        paste(input$illus, collapse = ", "), "\n", sep = "")
  })
  
  # Apprentissage et tests : uniquement quand on clique sur le bouton
  results <- eventReactive(input$fit, {
    d <- data()
    validate(need(length(input$active) > 0,
                  "Select at least one explanatory variable."))
    X <- d[, input$active, drop = FALSE]
    y <- d[[input$target]]
    
    tryCatch(
      withCallingHandlers({
        m <- ADL$new(standardize = input$standardize)$fit(X, y)
        
        # Matrice préparée utilisée par fit() : lignes complètes + recette du modèle
        keep <- stats::complete.cases(X) & !is.na(y)
        X_prep <- prepare_new(X[keep, , drop = FALSE], m$prep)
        y_prep <- factor(y[keep], levels = m$classes)
        
        list(model = m, wilks = wilks_summary(X_prep, y_prep))
      },
      warning = function(w) {
        showNotification(conditionMessage(w), type = "warning")
        invokeRestart("muffleWarning")
      }),
      error = function(e) validate(need(FALSE, conditionMessage(e)))
    )
  })
  
  output$model_summary <- renderPrint({
    old <- options(width = 200)
    on.exit(options(old))
    results()$model$summary(digits = 4)
  })
  
  output$wilks_table <- renderTable({
    w <- results()$wilks
    w$df1 <- as.integer(w$df1)
    w$df2 <- as.integer(w$df2)
    w$p_value <- format.pval(w$p_value, digits = 4, eps = 1e-4, na.form = "")
    w
  }, digits = 4, na = "")
  
  output$wilks_text <- renderText({
    w <- results()$wilks
    interpret_wilks_test(w$p_value[w$test == "Rao"])
  })
}

shinyApp(ui, server)