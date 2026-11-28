# Application Shiny du package adlR (issue #6)
library(shiny)
# Lecture d'un fichier texte (CSV, TXT) ou Excel, le texte devenant des facteurs
read_data_file <- function(path, name, sep, header, sheet = NULL) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("xlsx", "xls")) {
    d <- as.data.frame(readxl::read_excel(path, sheet = sheet, col_names = header))
    d[] <- lapply(d, function(v) if (is.character(v)) factor(v) else v)
    d
  } else {
    read.table(path, sep = sep, header = header,
               stringsAsFactors = TRUE, check.names = FALSE)
  }
}

ui <- fluidPage(
  titlePanel("adlR - Linear Discriminant Analysis"),
  tags$style("pre { white-space: pre; overflow-x: auto; }"),
  
  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Data file (CSV / TXT / XLSX)",
                accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls")),
      selectInput("sheet", "Excel sheet (if any)", choices = NULL),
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
                 textOutput("wilks_text")),
        tabPanel("Prediction",
                 fileInput("newfile", "New data to classify (same format)",
                           accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls")),
                 selectInput("newsheet", "Excel sheet (if any)", choices = NULL),
                 actionButton("predict", "Predict", class = "btn-primary"),
                 downloadButton("download_pred", "Download predictions"),
                 hr(),
                 verbatimTextOutput("pred_info"),
                 tableOutput("pred_table"))
      )
    )
  )
)

server <- function(input, output, session) {
  # Liste des feuilles quand un fichier Excel est choisi
  observeEvent(input$file, {
    ext <- tolower(tools::file_ext(input$file$name))
    sheets <- if (ext %in% c("xlsx", "xls")) readxl::excel_sheets(input$file$datapath) else character(0)
    updateSelectInput(session, "sheet", choices = sheets)
  })
  
  data <- reactive({
    req(input$file)
    sheet <- if (is.null(input$sheet) || input$sheet == "") NULL else input$sheet
    read_data_file(input$file$datapath, input$file$name,
                   input$sep, input$header, sheet)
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
  # Nouvelles données, lues avec les mêmes réglages que le fichier principal
  observeEvent(input$newfile, {
    ext <- tolower(tools::file_ext(input$newfile$name))
    sheets <- if (ext %in% c("xlsx", "xls")) readxl::excel_sheets(input$newfile$datapath) else character(0)
    updateSelectInput(session, "newsheet", choices = sheets)
  })
  
  new_data <- reactive({
    req(input$newfile)
    sheet <- if (is.null(input$newsheet) || input$newsheet == "") NULL else input$newsheet
    read_data_file(input$newfile$datapath, input$newfile$name,
                   input$sep, input$header, sheet)
  })
  
  # Prédiction : uniquement quand on clique sur le bouton
  predictions <- eventReactive(input$predict, {
    validate(need(input$fit > 0, "Fit the model first (Model tab)."))
    m <- results()$model
    nd <- new_data()
    vars <- m$prep$vars
    
    missing_vars <- setdiff(vars, names(nd))
    validate(need(length(missing_vars) == 0,
                  paste("Missing variable(s) in new data:",
                        paste(missing_vars, collapse = ", "))))
    
    # On prédit les lignes complètes, les autres restent vides
    keep <- stats::complete.cases(nd[, vars, drop = FALSE])
    pred <- factor(rep(NA, nrow(nd)), levels = m$classes)
    proba <- matrix(NA_real_, nrow(nd), length(m$classes),
                    dimnames = list(NULL, m$classes))
    
    tryCatch({
      if (any(keep)) {
        X_new <- nd[keep, vars, drop = FALSE]
        pred[keep] <- m$predict(X_new)
        proba[keep, ] <- m$predict_proba(X_new)
      }
    }, error = function(e) validate(need(FALSE, conditionMessage(e))))
    
    res <- data.frame(predicted = pred, round(as.data.frame(proba), 4),
                      check.names = FALSE)
    illus <- intersect(input$illus, names(nd))
    if (length(illus) > 0) {
      res <- cbind(nd[, illus, drop = FALSE], res)
    }
    list(table = res, n = nrow(nd), n_skipped = sum(!keep))
  })
  
  output$pred_info <- renderPrint({
    p <- predictions()
    cat(p$n - p$n_skipped, "observation(s) classified")
    if (p$n_skipped > 0) {
      cat(",", p$n_skipped, "skipped (missing values)")
    }
    cat("\n\nPredicted classes:\n")
    print(table(p$table$predicted))
  })
  
  output$pred_table <- renderTable(predictions()$table, digits = 4, na = "")
  # Téléchargement du tableau des prédictions (fichier texte, tabulation)
  output$download_pred <- downloadHandler(
    filename = function() {
      paste0("adlR_predictions_", Sys.Date(), ".txt")
    },
    content = function(file) {
      write.table(predictions()$table, file, sep = "\t",
                  row.names = FALSE, quote = FALSE, na = "")
    }
  )
}

shinyApp(ui, server)