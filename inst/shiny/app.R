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
  theme = bslib::bs_theme(bootswatch = "flatly"),
  
  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Data file (CSV / TXT / XLSX)",
                accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls")),
      conditionalPanel("output.is_excel",
                       selectInput("sheet", "Excel sheet", choices = NULL)),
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
                 selectInput("selection", "Variable selection",
                             choices = c("None" = "none", "Forward" = "forward",
                                         "Backward" = "backward", "Stepwise" = "stepwise")),
                 numericInput("alpha", "Significance level (selection)",
                              value = 0.01, min = 0.001, max = 0.5, step = 0.01),
                 actionButton("fit", "Fit the model", class = "btn-primary"),
                 hr(),
                 verbatimTextOutput("model_summary")),
        tabPanel("Prediction",
                 fileInput("newfile", "New data to classify (same format)",
                           accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls")),
                 conditionalPanel("output.is_excel_new",
                                  selectInput("newsheet", "Excel sheet", choices = NULL)),
                 actionButton("predict", "Predict", class = "btn-primary"),
                 downloadButton("download_pred", "Download predictions"),
                 hr(),
                 verbatimTextOutput("pred_info"),
                 tableOutput("pred_table"),
                 hr(),
                 h4("Classify one observation"),
                 helpText("Values are pre-filled with the median (numeric variables) or the first level (categorical variables) of the training data. Modify them before predicting. Variables marked 'not used by the model' were removed by the variable selection and have no effect on the prediction."),
                 uiOutput("single_inputs"),
                 actionButton("predict_one", "Predict this observation",
                              class = "btn-primary"),
                 verbatimTextOutput("single_result")),
        tabPanel("Evaluation",
                 radioButtons("eval_on", "Evaluate the model on",
                              choices = c("Training data (resubstitution)" = "train",
                                          "New data file (Prediction tab)" = "new")),
                 helpText("Resubstitution is optimistic: the model is evaluated on the data used to fit it. A test file not used for fitting, containing the target variable, gives an unbiased evaluation."),
                 actionButton("evaluate", "Evaluate", class = "btn-primary"),
                 hr(),
                 h4("Confusion matrix (observed classes in rows, predicted in columns)"),
                 tableOutput("conf_matrix"),
                 textOutput("error_rate"),
                 h4("Classification report"),
                 tableOutput("class_report"))
      )
    )
  )
)

server <- function(input, output, session) {
  # Le fichier choisi est-il un fichier Excel ? (sert à afficher la liste des feuilles)
  is_excel_file <- function(f) {
    !is.null(f) && tolower(tools::file_ext(f$name)) %in% c("xlsx", "xls")
  }
  output$is_excel <- reactive(is_excel_file(input$file))
  output$is_excel_new <- reactive(is_excel_file(input$newfile))
  outputOptions(output, "is_excel", suspendWhenHidden = FALSE)
  outputOptions(output, "is_excel_new", suspendWhenHidden = FALSE)
  # ---- Données ----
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
  
  # ---- Variables ----
  observeEvent(data(), {
    d <- data()
    cat_cols <- names(d)[vapply(d, is.factor, logical(1))]
    default_target <- if (length(cat_cols) > 0) cat_cols[1] else names(d)[1]
    updateSelectInput(session, "target", choices = names(d),
                      selected = default_target)
  })
  
  observeEvent(input$target, {
    others <- setdiff(names(data()), input$target)
    updateCheckboxGroupInput(session, "active", choices = others,
                             selected = others)
  })
  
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
  
  # ---- Modèle : uniquement quand on clique sur le bouton ----
  model <- eventReactive(input$fit, {
    d <- data()
    validate(need(length(input$active) > 0,
                  "Select at least one explanatory variable."))
    X <- d[, input$active, drop = FALSE]
    y <- d[[input$target]]
    
    tryCatch(
      withCallingHandlers(
        ADL$new(standardize = input$standardize,
                selection = input$selection,
                alpha = input$alpha,
                alpha_stay = input$alpha)$fit(X, y),
        warning = function(w) {
          showNotification(conditionMessage(w), type = "warning")
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) validate(need(FALSE, conditionMessage(e)))
    )
  })
  
  output$model_summary <- renderPrint({
    old <- options(width = 200)
    on.exit(options(old))
    model()$summary(digits = 4)
  })
  
  # ---- Prédiction ----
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
  
  predictions <- eventReactive(input$predict, {
    validate(need(input$fit > 0, "Fit the model first (Model tab)."))
    m <- model()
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
  
  output$download_pred <- downloadHandler(
    filename = function() {
      paste0("adlR_predictions_", Sys.Date(), ".txt")
    },
    content = function(file) {
      res <- predictions()$table
      res[] <- lapply(res, function(v) {
        if (is.numeric(v)) formatC(v, format = "f", digits = 4) else v
      })
      write.table(res, file, sep = "\t",
                  row.names = FALSE, quote = FALSE, na = "")
    }
  )
  # ---- Prédiction d'un individu saisi à la main ----
  output$single_inputs <- renderUI({
    m <- model()
    d <- data()
    sel <- m$selected_vars
    lapply(m$prep$vars, function(v) {
      id <- paste0("one_", make.names(v))
      if (v %in% m$prep$types$categorical) {
        used <- any(paste0(v, "_", m$prep$levels[[v]][-1]) %in% sel)
      } else {
        used <- v %in% sel
      }
      label <- if (used) v else paste(v, "(not used by the model)")
      
      if (v %in% m$prep$types$categorical) {
        selectInput(id, label, choices = m$prep$levels[[v]])
      } else {
        numericInput(id, label, value = round(stats::median(d[[v]], na.rm = TRUE), 4))
      }
    })
  })
  
  single_pred <- eventReactive(input$predict_one, {
    m <- model()
    vars <- m$prep$vars
    one <- lapply(vars, function(v) {
      val <- input[[paste0("one_", make.names(v))]]
      validate(need(!is.null(val) && !is.na(val) && val != "",
                    paste("Please enter a value for", v)))
      if (v %in% m$prep$types$categorical) {
        factor(val, levels = m$prep$levels[[v]])
      } else {
        as.numeric(val)
      }
    })
    names(one) <- vars
    X1 <- as.data.frame(one, check.names = FALSE)
    
    tryCatch(
      list(class = m$predict(X1), proba = m$predict_proba(X1)),
      error = function(e) validate(need(FALSE, conditionMessage(e)))
    )
  })
  
  output$single_result <- renderPrint({
    p <- single_pred()
    cat("Predicted class:", as.character(p$class), "\n\n")
    cat("Membership probabilities:\n")
    print(round(p$proba[1, ], 4))
  })
  # ---- Évaluation ----
  # Cible utilisée au moment de l'apprentissage (mémorisée au clic sur "Fit")
  fitted_target <- reactiveVal(NULL)
  observeEvent(input$fit, fitted_target(input$target))
  
  evaluation <- eventReactive(input$evaluate, {
    validate(need(input$fit > 0, "Fit the model first (Model tab)."))
    m <- model()
    target <- fitted_target()
    
    if (input$eval_on == "train") {
      d <- data()
    } else {
      validate(need(!is.null(input$newfile),
                    "Load a new data file in the Prediction tab."))
      d <- new_data()
    }
    
    vars <- m$prep$vars
    missing_vars <- setdiff(c(vars, target), names(d))
    validate(need(length(missing_vars) == 0,
                  paste("Missing variable(s) in the data:",
                        paste(missing_vars, collapse = ", "))))
    
    # On évalue les lignes complètes (variables du modèle et vraie classe)
    keep <- stats::complete.cases(d[, vars, drop = FALSE]) & !is.na(d[[target]])
    validate(need(any(keep), "No complete observation to evaluate."))
    
    tryCatch(
      m$evaluate_model(d[keep, vars, drop = FALSE], d[[target]][keep]),
      error = function(e) validate(need(FALSE, conditionMessage(e)))
    )
  })
  
  output$conf_matrix <- renderTable({
    as.data.frame.matrix(evaluation()$confusion_matrix)
  }, rownames = TRUE)
  
  output$error_rate <- renderText({
    acc <- evaluation()$classification_report["accuracy", "f1_score"]
    paste0("Accuracy: ", round(acc, 4), "  -  Error rate: ", round(1 - acc, 4))
  })
  
  output$class_report <- renderTable({
    r <- evaluation()$classification_report
    r$support <- as.integer(r$support)
    r
  }, rownames = TRUE, digits = 2, na = "")
}

shinyApp(ui, server)