# Sépare la variable cible (classes) des variables explicatives
# data   : data.frame contenant toutes les variables
# target : nom de la variable cible (texte)
split_xy <- function(data, target) {
  data <- as.data.frame(data)
  
  if (!target %in% names(data)) {
    stop("Target variable '", target, "' not found in data.")
  }
  
  y <- droplevels(as.factor(data[[target]]))
  if (nlevels(y) < 2) {
    stop("The target variable must have at least 2 classes.")
  }
  
  X <- data[, setdiff(names(data), target), drop = FALSE]
  
  list(X = X, y = y)
}

# Identifier les types des variables explicatives
detect_var_types <- function(X) {
  
  # Detecter les variables numeriques
  is_num <- vapply(X, is.numeric, logical(1))
  
  # Detecter les variables categorielles
  is_cat <- vapply(X, function(v) {
    is.factor(v) || is.character(v) || is.logical(v)
  }, logical(1))
  
  # Reperer les types non pris en charge
  other <- names(X)[!is_num & !is_cat]
  
  if (length(other) > 0) {
    stop(
      "Unsupported variable type for: ",
      paste(other, collapse = ", ")
    )
  }
  
  # Retourner les noms des variables selon leur type
  list(
    numeric = names(X)[is_num],
    categorical = names(X)[is_cat]
  )
}

# Traite les observations avec valeurs manquantes (dans X ou dans y)
# na_action : "omit" (supprimer + avertir) ou "fail" (arrêter)
handle_missing <- function(X, y, na_action = c("omit", "fail")) {
  na_action <- match.arg(na_action)
  
  complete <- stats::complete.cases(X) & !is.na(y)
  n_removed <- sum(!complete)
  
  if (n_removed > 0) {
    if (na_action == "fail") {
      stop(n_removed, " observation(s) contain missing values.")
    }
    warning(n_removed, " observation(s) with missing values removed.")
  }
  
  list(
    X = X[complete, , drop = FALSE],
    y = droplevels(y[complete]),
    n_removed = n_removed
  )
}
# Remplace chaque variable catégorielle par K-1 indicatrices 0/1
# cat_vars    : noms des variables catégorielles
# levels_list : modalités à utiliser (NULL = les déduire de X)
encode_categorical <- function(X, cat_vars, levels_list = NULL) {
  if (length(cat_vars) == 0) {
    return(list(X = X, levels = list()))
  }
  
  if (is.null(levels_list)) {
    levels_list <- lapply(X[cat_vars], function(v) levels(droplevels(as.factor(v))))
  }
  
  for (var in cat_vars) {
    lev <- levels_list[[var]]
    v <- as.character(X[[var]])
    for (l in lev[-1]) {
      X[[paste0(var, "_", l)]] <- as.numeric(v == l)
    }
    X[[var]] <- NULL
  }
  
  list(X = X, levels = levels_list)
}

# Centre et réduit les variables quantitatives
# center, scale : valeurs à utiliser (NULL = les calculer sur X)
scale_numeric <- function(X, num_vars, center = NULL, scale = NULL) {
  if (length(num_vars) == 0) {
    return(list(X = X, center = numeric(0), scale = numeric(0)))
  }
  
  if (is.null(center)) center <- vapply(X[num_vars], mean, numeric(1))
  if (is.null(scale))  scale  <- vapply(X[num_vars], stats::sd, numeric(1))
  
  constant <- num_vars[scale == 0]
  if (length(constant) > 0) {
    stop("Constant variable(s) cannot be standardized: ",
         paste(constant, collapse = ", "))
  }
  
  for (var in num_vars) {
    X[[var]] <- (X[[var]] - center[[var]]) / scale[[var]]
  }
  
  list(X = X, center = center, scale = scale)
}

# Enchaîne toute la préparation des données d'apprentissage
prepare_train <- function(data, target, standardize = FALSE,
                          na_action = c("omit", "fail")) {
  na_action <- match.arg(na_action)
  
  xy <- split_xy(data, target)
  xy <- handle_missing(xy$X, xy$y, na_action)
  if (nlevels(xy$y) < 2) {
    stop("At least 2 classes are required after removing missing values.")
  }
  types <- detect_var_types(xy$X)
  enc <- encode_categorical(xy$X, types$categorical)
  X <- enc$X
  
  center <- NULL
  scale <- NULL
  if (standardize) {
    sc <- scale_numeric(X, types$numeric)
    X <- sc$X
    center <- sc$center
    scale <- sc$scale
  }
  
  X <- as.matrix(X)
  
  prep <- list(
    target = target,
    vars = names(xy$X),
    types = types,
    levels = enc$levels,
    standardize = standardize,
    center = center,
    scale = scale,
    columns = colnames(X)
  )
  
  list(X = X, y = xy$y, prep = prep, n_removed = xy$n_removed)
}
# Prépare de nouvelles données avec la recette de l'apprentissage
# prep : recette renvoyée par prepare_train()
prepare_new <- function(newdata, prep) {
  newdata <- as.data.frame(newdata)
  
  missing_vars <- setdiff(prep$vars, names(newdata))
  if (length(missing_vars) > 0) {
    stop("Missing variable(s) in new data: ",
         paste(missing_vars, collapse = ", "))
  }
  X <- newdata[, prep$vars, drop = FALSE]
  
  num_ok <- vapply(X[prep$types$numeric], is.numeric, logical(1))
  if (!all(num_ok)) {
    stop("Variable(s) should be numeric: ",
         paste(prep$types$numeric[!num_ok], collapse = ", "))
  }
  
  if (anyNA(X)) {
    stop("New data contain missing values.")
  }
  
  for (var in prep$types$categorical) {
    unknown <- setdiff(unique(as.character(X[[var]])), prep$levels[[var]])
    if (length(unknown) > 0) {
      stop("Unknown level(s) for '", var, "': ",
           paste(unknown, collapse = ", "))
    }
  }
  
  X <- encode_categorical(X, prep$types$categorical, prep$levels)$X
  if (prep$standardize) {
    X <- scale_numeric(X, prep$types$numeric, prep$center, prep$scale)$X
  }
  
  as.matrix(X[, prep$columns, drop = FALSE])
}
