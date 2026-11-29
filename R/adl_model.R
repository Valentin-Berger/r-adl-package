#' Predictive linear discriminant analysis (R6 class)
#'
#' @description
#' \code{ADL} is an R6 class that fits a predictive linear discriminant analysis
#' (LDA) computed from its statistical formulas. It follows the scikit-learn
#' style: create the model with \code{ADL$new()}, fit it with
#' \code{$fit(X, y)}, then classify new observations with \code{$predict(X)} and
#' \code{$predict_proba(X)}. Categorical predictors are automatically encoded
#' into 0/1 indicators (the first level being the reference), observations with
#' missing values can be removed, and a stepwise variable selection based on
#' Wilks' Lambda can be applied.
#'
#' @section Constructor:
#' \preformatted{ADL$new(standardize = FALSE, priors = NULL,
#'         na_action = c("omit", "fail"),
#'         selection = c("none", "forward", "backward", "stepwise"),
#'         alpha = 0.01, alpha_stay = 0.05)}
#' \describe{
#'   \item{\code{standardize}}{Logical. If \code{TRUE}, numeric predictors are
#'     centered and scaled. The predicted classes are unchanged; only the
#'     coefficients change (they become comparable between variables).}
#'   \item{\code{priors}}{\code{NULL} (class proportions of the training sample)
#'     or a numeric vector of prior probabilities, one per class, summing to 1.
#'     It can be named by class.}
#'   \item{\code{na_action}}{\code{"omit"} removes the observations with missing
#'     values (with a warning); \code{"fail"} stops with an error.}
#'   \item{\code{selection}}{Variable selection method: \code{"none"},
#'     \code{"forward"}, \code{"backward"} or \code{"stepwise"}.}
#'   \item{\code{alpha}}{Significance level for a variable to enter the model
#'     (forward and stepwise selection).}
#'   \item{\code{alpha_stay}}{Significance level for a variable to stay in the
#'     model (backward and stepwise selection).}
#' }
#'
#' @section Methods:
#' \describe{
#'   \item{\code{$fit(X, y)}}{Fits the model. \code{X} is a data frame of the
#'     active explanatory variables (numeric and/or categorical) and \code{y} a
#'     vector (factor) of classes with at least 2 levels. Returns the model
#'     invisibly, so that calls can be chained.}
#'   \item{\code{$predict(X)}}{Returns a factor with the predicted class of each
#'     row of \code{X}. \code{X} must contain the variables used in
#'     \code{fit()}; extra columns are ignored.}
#'   \item{\code{$predict_proba(X)}}{Returns a matrix of membership
#'     probabilities, with one row per observation and one column per class.}
#'   \item{\code{$evaluate_model(X_test, y_test)}}{Predicts \code{X_test} and
#'     compares the predictions with the observed classes \code{y_test}.
#'     Returns a list with \code{confusion_matrix} (observed classes in rows,
#'     predicted classes in columns) and \code{classification_report}
#'     (precision, recall, F1-score, accuracy).}
#'   \item{\code{$print()}}{Prints a short description of the model.}
#'   \item{\code{$summary(digits = 6)}}{Prints the detailed results: class sizes
#'     and priors, class barycenters, classification functions (coefficients
#'     and constants), Wilks' Lambda with the Bartlett and Rao tests, the
#'     contribution of each variable (partial F test) and, if a selection was
#'     used, its steps.}
#' }
#'
#' @section Fields:
#' After \code{fit()}, the model exposes in particular: \code{classes},
#' \code{n_k} and \code{pi_k} (class sizes and priors), \code{barycenters},
#' \code{W} (pooled within-class covariance matrix), \code{coefficients} (one
#' column per class), \code{constants}, \code{selected_vars},
#' \code{contribution}, \code{selection_steps} and \code{wilks}.
#'
#' @references Rakotomalala R., \emph{Pratique de l'Analyse Discriminante
#'   Lineaire}, Universite Lumiere Lyon 2.
#'
#' @format An \code{R6ClassGenerator} object.
#'
#' @examples
#' # Fit the model on the brandy data
#' model <- ADL$new()
#' model$fit(eaux_train[, -1], eaux_train$TYPE)
#' model
#' model$summary(digits = 4)
#'
#' # Predict and evaluate on the test sample
#' head(model$predict_proba(eaux_test[, -1]))
#' model$evaluate_model(eaux_test[, -1], eaux_test$TYPE)$confusion_matrix
#'
#' # Forward selection of the variables
#' fwd <- ADL$new(selection = "forward")$fit(eaux_train[, -1], eaux_train$TYPE)
#' fwd$selected_vars
#'
#' @importFrom R6 R6Class
#' @export
# Classe R6 de l'analyse discriminante linéaire prédictive
ADL <- R6::R6Class("ADL",
                   public = list(
                     # Réglages (choisis à la création)
                     standardize = NULL,
                     priors = NULL,
                     na_action = NULL,
                     selection = NULL,        # méthode de sélection : "none", "forward", "backward", "stepwise"
                     alpha = NULL,            # seuil d'entrée d'une variable (forward, stepwise)
                     alpha_stay = NULL,       # seuil de maintien d'une variable (backward, stepwise)
                     
                     # Résultats de l'apprentissage (remplis par fit)
                     fitted = FALSE,
                     classes = NULL,
                     prep = NULL,
                     n_obs = NULL,
                     n_removed = NULL,
                     n_k = NULL,
                     pi_k = NULL,
                     barycenters = NULL,
                     W = NULL,
                     coefficients = NULL,
                     constants = NULL,
                     selected_vars = NULL,    # noms des colonnes retenues par la sélection
                     selection_steps = NULL,  # tableau des étapes de la sélection
                     contribution = NULL,     # contribution de chaque variable retenue
                     wilks = NULL,
                     initialize = function(standardize = FALSE, priors = NULL,
                                           na_action = c("omit", "fail"),
                                           selection = c("none", "forward", "backward", "stepwise"),
                                           alpha = 0.01, alpha_stay = 0.05) {
                       if (!is.logical(standardize) || length(standardize) != 1 ||
                           is.na(standardize)) {
                         stop("'standardize' must be TRUE or FALSE.")
                       }
                       check_alpha_value(alpha, "alpha")            # refuse un seuil hors de ]0 ; 1[
                       check_alpha_value(alpha_stay, "alpha_stay")  # idem pour le seuil de maintien
                       self$standardize <- standardize
                       self$priors <- priors
                       self$na_action <- match.arg(na_action)
                       self$selection <- match.arg(selection)       # refuse toute méthode inconnue
                       self$alpha <- alpha                          # mémorise le seuil d'entrée
                       self$alpha_stay <- alpha_stay                # mémorise le seuil de maintien
                     },
                     
                     # Apprentissage : X = data.frame des variables actives, y = classes
                     fit = function(X, y) {
                       X <- as.data.frame(X)
                       if (length(y) != nrow(X)) {
                         stop("X and y must have the same number of observations.")
                       }
                       target <- ".adl_target"
                       if (target %in% names(X)) {
                         stop("'", target, "' is a reserved column name.")
                       }
                       data <- X
                       data[[target]] <- y
                       
                       # Préparation des données (issue #2)
                       tr <- prepare_train(data, target,
                                           standardize = self$standardize,
                                           na_action = self$na_action)
                       
                       # Proportions (issue #3)
                       pr <- compute_priors(tr$y, self$priors)
                       
                       # Sélection des variables
                       selected_vars <- colnames(tr$X)          # par défaut : toutes les colonnes
                       selection_steps <- NULL                  # pas d'étapes si aucune sélection
                       if (self$selection != "none") {
                         sel <- switch(self$selection,          # lance la méthode choisie
                                       forward  = forward_selection(tr$X, tr$y, alpha = self$alpha),
                                       backward = backward_selection(tr$X, tr$y, alpha_stay = self$alpha_stay),
                                       stepwise = stepwise_selection(tr$X, tr$y, alpha_enter = self$alpha,
                                                                     alpha_stay = self$alpha_stay))
                         if (length(sel$selected) == 0) {       # aucune variable retenue : arrêt avec message clair
                           stop("No variable selected (method: ", self$selection, ").")
                         }
                         tr$X <- tr$X[, sel$selected, drop = FALSE]   # ne garde que les colonnes retenues
                         selected_vars <- sel$selected
                         selection_steps <- sel$steps
                       }
                       
                       # Barycentres (issue #3), calculés sur les variables retenues
                       G <- compute_barycenters(tr$X, tr$y)
                       
                       # Covariance intra-classes et coefficients (issue #8)
                       W <- compute_pooled_cov(tr$X, tr$y, G)
                       check_cov_matrix(W, ncol(tr$X))
                       cf <- compute_coefficients(W, G, pr$pi_k)
                       
                       # Contribution de chaque variable retenue au modèle final
                       contribution <- variable_contribution(tr$X, tr$y)
                       
                       # Significativité globale (Lambda de Wilks, Bartlett, Rao), issue #22
                       wilks <- wilks_summary(tr$X, tr$y)
                       
                       # Stockage des résultats dans le modèle
                       self$classes <- levels(tr$y)
                       self$prep <- tr$prep
                       self$n_obs <- nrow(tr$X)
                       self$n_removed <- tr$n_removed
                       self$n_k <- pr$n_k
                       self$pi_k <- pr$pi_k
                       self$barycenters <- G
                       self$W <- W
                       self$coefficients <- cf$coefficients
                       self$constants <- cf$constants
                       self$selected_vars <- selected_vars       # colonnes retenues
                       self$selection_steps <- selection_steps   # étapes de la sélection
                       self$contribution <- contribution         # tableau de contribution
                       self$wilks <- wilks                       # tableau de Wilks (issue #22)
                       self$fitted <- TRUE
                       
                       invisible(self)
                     },
                     # Prediction : X = data.frame des variables actives
                     predict = function(X){
                       # Verifier si le modèle a été entrainé
                       if(!self$fitted){
                         stop("The model must be fitted before making predictions.")
                       }
                       # Préparation des données de test
                       X_test <-prepare_new(X, self$prep)
                       # Ne garde que les colonnes retenues à l'apprentissage
                       X_test <- X_test[, self$selected_vars, drop = FALSE]
                       # Calcul des score discriminants
                       scores <- compute_score(X_test, 
                                               self$coefficients, 
                                               self$constants)
                       # Détermination des classes
                       predictions <- predict_class(scores, self$classes)
                       return(predictions)
                     },
                     # Calcul des probabilité d'appartenance aux classes
                     # X : data.frame des variables actives
                     predict_proba = function(X){
                       # Verifier si le modèle à été entrainé
                       if (!self$fitted) {
                         stop("The model must be fitted before making predictions.")
                       }
                       # Préparation des données de test
                       X_test <- prepare_new(X, self$prep)
                       # Ne garde que les colonnes retenues à l'apprentissage
                       X_test <- X_test[, self$selected_vars, drop = FALSE]
                       # Calcul des scores discriminants
                       scores <- compute_score(X_test, 
                                               self$coefficients, 
                                               self$constants)
                       # Calcul des probabilités à partir des scores
                       probas <-compute_probas(scores)
                       return(probas)
                     },
                     # Méthode réalisant la prédiction et qui affiche les indicateurs d'évaluation du modèle
                     evaluate_model = function(X_test, y_test){
                       # Verifier si le modèle a été entrainé
                       if (!self$fitted) {
                         stop("The model must be fitted before evaluating variables.")
                       }
                       # Appel de la méthode predict qui prépare les données de test et réalise la prédition
                       y_pred <- self$predict(X_test)
                       # Création de la matrice de confusion
                       conf_matrix <- get_confusion_matrix(y_pred, y_test)
                       # Création du rapport d'évaluation du modèle
                       report <- classification_report(conf_matrix)
                       return(list(
                         confusion_matrix = conf_matrix,
                         classification_report = report
                       ))
                     },
                     
                     # Affichage succinct du modèle
                     print = function(...) {
                       cat("Linear Discriminant Analysis (adlR)\n")
                       if (!self$fitted) {
                         cat("Model not fitted yet: use $fit(X, y).\n")
                         return(invisible(self))
                       }
                       
                       cat("Classes      :", length(self$classes), "-",
                           paste(self$classes, collapse = ", "), "\n")
                       cat("Observations :", self$n_obs)
                       if (self$n_removed > 0) {
                         cat(" (", self$n_removed, " removed: missing values)", sep = "")
                       }
                       cat("\n")
                       cat("Variables    :", length(self$prep$vars), "->",
                           length(self$prep$columns), "columns after encoding\n")
                       # Méthode de sélection et seuils utilisés
                       thresholds <- switch(self$selection,
                                            none = "",
                                            forward = paste0(" (alpha = ", self$alpha, ")"),
                                            backward = paste0(" (alpha_stay = ", self$alpha_stay, ")"),
                                            stepwise = paste0(" (alpha = ", self$alpha,
                                                              ", alpha_stay = ", self$alpha_stay, ")"))
                       cat("Selection    :", self$selection, thresholds, sep = "")
                       cat("\n")
                       if (self$selection != "none") {
                         cat("Kept columns :", length(self$selected_vars), "of",
                             length(self$prep$columns), "-",
                             paste(self$selected_vars, collapse = ", "), "\n")
                       }
                       cat("Standardized :", self$standardize, "\n")
                       cat("Priors       :",
                           paste0(names(self$pi_k), " = ", round(self$pi_k, 4), collapse = ", "),
                           "\n")
                       
                       invisible(self)
                     }
                     ,
                     
                     # Affichage détaillé du modèle
                     summary = function(digits = 6, ...) {
                       self$print()
                       if (!self$fitted) {
                         return(invisible(self))
                       }
                       
                       cat("\nClass sizes and priors:\n")
                       print(data.frame(n = self$n_k, prior = round(self$pi_k, digits)))
                       
                       cat("\nClass barycenters:\n")
                       print(round(self$barycenters, digits))
                       
                       cat("\nClassification functions:\n")
                       print(round(rbind(self$coefficients, constant = self$constants), digits))
                       
                       # Significativité globale (issue #22)
                       cat("\nGlobal significance (Wilks' Lambda):\n")
                       w <- self$wilks
                       p_rao <- w$p_value[w$test == "Rao"]
                       w$statistic <- round(w$statistic, digits)
                       w$df1 <- ifelse(is.na(w$df1), "", w$df1)
                       w$df2 <- ifelse(is.na(w$df2), "", w$df2)
                       w$p_value <- format.pval(w$p_value, digits = 4, eps = 1e-4, na.form = "")
                       print(w, row.names = FALSE)
                       cat(interpret_wilks_test(p_rao), "\n")
                       
                       # Pertinence des variables retenues
                       cat("\nVariable contribution (partial F test, most useful first):\n")
                       print(self$contribution, digits = 4, row.names = FALSE)
                       
                       # Étapes de la sélection, s'il y en a eu
                       if (!is.null(self$selection_steps) && nrow(self$selection_steps) > 0) {
                         cat("\nSelection steps:\n")
                         print(self$selection_steps, digits = 4, row.names = FALSE)
                       }
                       
                       invisible(self)
                     }
                   )
)