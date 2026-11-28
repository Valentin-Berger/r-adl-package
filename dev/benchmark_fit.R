# Mesure des performances de ADL$fit() (issue #13)
# Lancement depuis la racine du projet : source("dev/benchmark_fit.R")

devtools::load_all()

wave <- as.data.frame(readxl::read_excel(
  "data-raw/Data_Illustration_Livre_ADL.xlsx", sheet = "WAVE_NOISE"))
X <- wave[, names(wave) != "classe"]
y <- factor(wave$classe)

# Temps moyen d'une fonction, après un premier appel non compté
time_mean <- function(f, reps = 20) {
  f()
  system.time(for (i in seq_len(reps)) f())[["elapsed"]] / reps
}

# 1. Comparaison avec MASS::lda (5000 individus, 61 variables)
t_adl  <- time_mean(function() ADL$new()$fit(X, y))
t_mass <- time_mean(function() MASS::lda(X, y))
cat(sprintf("ADL$fit()   : %.4f s\nMASS::lda() : %.4f s\n", t_adl, t_mass))

# 2. Evolution du temps avec le nombre d'individus
sizes <- c(5000, 10000, 20000, 50000)
times <- sapply(sizes, function(n) {
  idx <- rep_len(seq_len(nrow(X)), n)
  X_n <- X[idx, ]
  y_n <- y[idx]
  time_mean(function() ADL$new()$fit(X_n, y_n), reps = 5)
})
print(data.frame(n = sizes, seconds = round(times, 4)))