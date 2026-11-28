# Classe R6 de l'analyse discriminante linéaire prédictive
ADL <- R6::R6Class("ADL",
                   public = list(
                     # Réglages (choisis à la création)
                     standardize = NULL,
                     priors = NULL,
                     na_action = NULL,
                     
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
                     
                     initialize = function(standardize = FALSE, priors = NULL,
                                           na_action = c("omit", "fail")) {
                       if (!is.logical(standardize) || length(standardize) != 1 ||
                           is.na(standardize)) {
                         stop("'standardize' must be TRUE or FALSE.")
                       }
                       self$standardize <- standardize
                       self$priors <- priors
                       self$na_action <- match.arg(na_action)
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
                       
                       # Proportions et barycentres (issue #3)
                       pr <- compute_priors(tr$y, self$priors)
                       G <- compute_barycenters(tr$X, tr$y)
                       
                       # Covariance intra-classes et coefficients (issue #8)
                       W <- compute_pooled_cov(tr$X, tr$y, G)
                       check_cov_matrix(W, ncol(tr$X))
                       cf <- compute_coefficients(W, G, pr$pi_k)
                       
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
                     }
                     ,
                     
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
                       
                       invisible(self)
                     }
                   )
)
