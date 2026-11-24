library(readxl)

chemin <- "data-raw/Data_Illustration_Livre_ADL.xlsx"

excel_sheets(chemin)

eaux_train <- read_excel(chemin, sheet = "DATA_2_TRAIN")
eaux_test <- read_excel(chemin, sheet = "DATA_2_TEST")

dim(eaux_train)
dim(eaux_test)
str(eaux_train)
table(eaux_train$TYPE)


# Nettoyage : data.frame classique et cible en facteur
eaux_train <- as.data.frame(eaux_train)
eaux_test  <- as.data.frame(eaux_test)

eaux_train$TYPE <- factor(eaux_train$TYPE)
eaux_test$TYPE  <- factor(
  eaux_test$TYPE,
  levels = levels(eaux_train$TYPE)
)

# Enregistrement dans le package
usethis::use_data(eaux_train, eaux_test, overwrite = TRUE)
