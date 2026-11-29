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
  # Thème de base (bslib) : couleurs principales reprises par la feuille de style ci-dessous
  theme = bslib::bs_theme(bootswatch = "flatly", primary = "#1F3A93",
                          secondary = "#D64545"),
  # Feuille de style personnalisée (deux couleurs : bleu #1F3A93 et corail #D64545)
  tags$head(tags$style(HTML("
body {
  background: #f3f6fc;
}
.adl-hero {
  background: #1f3a93;
  border-bottom: 6px solid #d64545;
  color: #ffffff;
  padding: 22px 30px;
  border-radius: 16px;
  margin: 14px 0 20px 0;
  box-shadow: 0 4px 16px rgba(31, 58, 147, 0.25);
  position: relative;
  overflow: hidden;
}
.adl-hero::after {
  content: '';
  position: absolute;
  right: -35px;
  top: -45px;
  width: 170px;
  height: 170px;
  border-radius: 50%;
  background: #d64545;
}
.adl-hero::before {
  content: '';
  position: absolute;
  right: 95px;
  top: 40px;
  width: 70px;
  height: 70px;
  border-radius: 50%;
  border: 6px solid rgba(255, 255, 255, 0.25);
}
.adl-hero > div {
  position: relative;
  z-index: 1;
}
.adl-hero-title {
  font-size: 2.4rem;
  font-weight: 700;
  letter-spacing: 1px;
  line-height: 1.1;
}
.adl-hero-sub {
  font-size: 1.15rem;
  opacity: 0.95;
}
.adl-hero-tag {
  margin-top: 6px;
  font-size: 0.85rem;
  opacity: 0.8;
}
.well {
  background: #ffffff;
  border: none;
  border-radius: 14px;
  box-shadow: 0 2px 10px rgba(20, 41, 95, 0.08);
}
.adl-example {
  background: #eef2ff;
  border: 1px dashed #9db0ee;
  border-radius: 12px;
  padding: 10px 12px 8px 12px;
  margin-bottom: 14px;
}
.adl-example h5 {
  color: #1f3a93;
  font-weight: 700;
  margin-top: 0;
}
.adl-example .shiny-text-output {
  font-size: 0.85rem;
  color: #1f3a93;
  margin-top: 6px;
}
h4, h5 {
  color: #1f3a93;
}
.nav-pills > li > a,
.nav-pills .nav-link {
  color: #1f3a93 !important;
  font-weight: 600;
  border-radius: 999px;
  margin-right: 6px;
  padding: 7px 18px;
}
.nav-pills > li.active > a,
.nav-pills > li.active > a:hover,
.nav-pills > li.active > a:focus,
.nav-pills .nav-link.active {
  background-color: #1f3a93 !important;
  color: #ffffff !important;
}
.tab-content {
  background: #ffffff;
  border-radius: 14px;
  padding: 18px 20px;
  margin-top: 14px;
  box-shadow: 0 2px 10px rgba(20, 41, 95, 0.08);
}
.btn-primary {
  border: none;
  border-radius: 999px;
  padding: 8px 22px;
  font-weight: 600;
  box-shadow: 0 2px 6px rgba(31, 58, 147, 0.3);
}
.btn-primary:hover {
  background-color: #d64545 !important;
}
.btn-sm {
  padding: 5px 14px;
}
.btn-outline-primary {
  border-radius: 999px;
  font-weight: 600;
}
pre.shiny-text-output {
  background: #fbfcff;
  border: 1px solid #dfe5f3;
  border-left: 5px solid #d64545;
  border-radius: 10px;
  font-size: 12.5px;
  color: #1f3a93;
}
.table > thead > tr > th,
table.table thead th {
  background: #1f3a93;
  color: #ffffff;
  border: none;
}
.table > tbody > tr:nth-child(even) > td,
.table > tbody > tr:nth-child(even) > th {
  background: #f3f6fc;
}
#error_rate {
  display: inline-block;
  background: #fff3f3;
  color: #a82a2a;
  border: 1px solid #f1c0c0;
  padding: 6px 16px;
  border-radius: 999px;
  font-weight: 700;
  margin: 8px 0 14px 0;
}
.help-block, .form-text {
  color: #5b6784;
}
.nav-pills {
  counter-reset: step;
}
.nav-pills > li > a::before,
.nav-pills .nav-link::before {
  counter-increment: step;
  content: counter(step);
  display: inline-block;
  width: 22px;
  height: 22px;
  line-height: 22px;
  text-align: center;
  border-radius: 50%;
  background: #d64545;
  color: #ffffff;
  font-size: 12px;
  margin-right: 8px;
}
.nav-pills > li.active > a::before,
.nav-pills .nav-link.active::before {
  background: #ffffff;
  color: #d64545;
}
.adl-cards {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(130px, 1fr));
  gap: 12px;
  margin: 14px 0;
}
.adl-card {
  background: #f3f6fc;
  border-radius: 12px;
  border-top: 4px solid #d64545;
  padding: 12px 14px;
}
.adl-card-value {
  font-size: 1.6rem;
  font-weight: 800;
  color: #1f3a93;
  line-height: 1.1;
}
.adl-card-label {
  font-size: 0.8rem;
  color: #5b6784;
  margin-top: 2px;
}
.btn-primary,
.btn-outline-primary {
  transition: transform 0.12s ease;
}
.btn-primary:hover,
.btn-outline-primary:hover {
  transform: translateY(-1px);
}
"))),
  
  # Bandeau de titre
  div(class = "adl-hero",
      div(class = "adl-hero-title", "adlR"),
      div(class = "adl-hero-sub", "Predictive Linear Discriminant Analysis"),
      div(class = "adl-hero-tag",
          "R6 class  |  Wilks' lambda  |  forward - backward - stepwise")),
  
  sidebarLayout(
    sidebarPanel(
      # Jeux de données d'exemple livrés avec le package (inst/extdata)
      div(class = "adl-example",
          h5("Try an example dataset"),
          selectInput("example", NULL,
                      choices = c("Choose an example..." = "",
                                  "Brandies (eaux-de-vie) - training set" = "eaux_train.txt",
                                  "Brandies (eaux-de-vie) - test set" = "eaux_test.txt",
                                  "Palmer Penguins" = "penguins.txt",
                                  "DATA 1 (book example, 2 classes)" = "data1.txt")),
          actionButton("load_example", "Load this dataset",
                       icon = icon("check"), class = "btn-primary btn-sm"),
          textOutput("source_label")),
      h5("Or use your own file"),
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
      tabsetPanel(id = "tabs", type = "pills",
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
                 actionButton("fit", "Fit the model", icon = icon("play"), class = "btn-primary"),
                 hr(),
                 # Cartes de synthèse (observations, classes, colonnes retenues, lambda)
                 uiOutput("model_cards"),
                 verbatimTextOutput("model_summary")),
        tabPanel("Prediction",
                 fileInput("newfile", "New data to classify (same format)",
                           accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls")),
                 conditionalPanel("output.is_excel_new",
                                  selectInput("newsheet", "Excel sheet", choices = NULL)),
                 actionButton("load_test_example",
                              "Use the example test file (eaux_test)",
                              icon = icon("download"), class = "btn-outline-primary btn-sm"),
                 textOutput("new_source_label"),
                 br(),
                 actionButton("predict", "Predict", icon = icon("play"), class = "btn-primary"),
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
                 actionButton("evaluate", "Evaluate", icon = icon("play"), class = "btn-primary"),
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
  # Source des données : fichier envoyé par l'utilisateur OU jeu d'exemple du package
  source_file <- reactiveVal(NULL)   # données d'apprentissage
  new_source  <- reactiveVal(NULL)   # nouvelles données (onglet Prediction)
  # Chemin d'un fichier d'exemple installé avec le package ("" s'il est introuvable)
  example_path <- function(file) system.file("extdata", file, package = "adlR")
  output$is_excel <- reactive(is_excel_file(source_file()))
  output$is_excel_new <- reactive(is_excel_file(new_source()))
  outputOptions(output, "is_excel", suspendWhenHidden = FALSE)
  outputOptions(output, "is_excel_new", suspendWhenHidden = FALSE)
  # ---- Données ----
  observeEvent(input$file, {
    source_file(list(path = input$file$datapath, name = input$file$name))
  })
  
  # Bouton "Load this dataset" : lit le fichier d'exemple choisi
  observeEvent(input$load_example, {
    req(input$example != "")
    p <- example_path(input$example)
    if (p == "") {
      showNotification("Example file not found. Try reinstalling 'adlR'.",
                       type = "error")
      return()
    }
    # Les fichiers d'exemple sont séparés par des tabulations, avec en-têtes
    source_file(list(path = p, name = input$example, sep = "\t", header = TRUE))
  })
  
  output$source_label <- renderText({
    s <- source_file()
    if (is.null(s)) "No data loaded yet." else paste("Loaded:", s$name)
  })
  
  observeEvent(source_file(), {
    s <- source_file()
    ext <- tolower(tools::file_ext(s$name))
    sheets <- if (ext %in% c("xlsx", "xls")) readxl::excel_sheets(s$path) else character(0)
    updateSelectInput(session, "sheet", choices = sheets)
  })
  
  data <- reactive({
    s <- source_file()
    req(s)
    sheet <- if (is.null(input$sheet) || input$sheet == "") NULL else input$sheet
    sep <- if (is.null(s$sep)) input$sep else s$sep
    header <- if (is.null(s$header)) input$header else s$header
    read_data_file(s$path, s$name, sep, header, sheet)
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
  
  # Quatre cartes de synthèse affichées au-dessus du summary()
  output$model_cards <- renderUI({
    m <- model()
    lambda <- m$wilks$statistic[1]       # 1re ligne du tableau de Wilks = lambda
    card <- function(value, label) {
      div(class = "adl-card",
          div(class = "adl-card-value", value),
          div(class = "adl-card-label", label))
    }
    div(class = "adl-cards",
        card(m$n_obs, "observations"),
        card(length(m$classes), "classes"),
        card(paste0(length(m$selected_vars), " / ", length(m$prep$columns)),
             "columns kept"),
        card(format(round(lambda, 4), nsmall = 4), "Wilks' lambda"))
  })
  
  output$model_summary <- renderPrint({
    old <- options(width = 200)
    on.exit(options(old))
    model()$summary(digits = 4)
  })
  
  # ---- Prédiction ----
  observeEvent(input$newfile, {
    new_source(list(path = input$newfile$datapath, name = input$newfile$name))
  })
  
  # Bouton "Use the example test file" : charge eaux_test.txt
  observeEvent(input$load_test_example, {
    p <- example_path("eaux_test.txt")
    if (p == "") {
      showNotification("Example file not found. Try reinstalling 'adlR'.",
                       type = "error")
      return()
    }
    new_source(list(path = p, name = "eaux_test.txt", sep = "\t", header = TRUE))
  })
  
  output$new_source_label <- renderText({
    s <- new_source()
    if (is.null(s)) "No file loaded." else paste("Loaded:", s$name)
  })
  
  observeEvent(new_source(), {
    s <- new_source()
    ext <- tolower(tools::file_ext(s$name))
    sheets <- if (ext %in% c("xlsx", "xls")) readxl::excel_sheets(s$path) else character(0)
    updateSelectInput(session, "newsheet", choices = sheets)
  })
  
  new_data <- reactive({
    s <- new_source()
    req(s)
    sheet <- if (is.null(input$newsheet) || input$newsheet == "") NULL else input$newsheet
    sep <- if (is.null(s$sep)) input$sep else s$sep
    header <- if (is.null(s$header)) input$header else s$header
    read_data_file(s$path, s$name, sep, header, sheet)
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
      validate(need(!is.null(new_source()),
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