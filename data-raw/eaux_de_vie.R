library(readxl)

chemin <- "data-raw/Data_Illustration_Livre_ADL.xlsx"

excel_sheets(chemin)

eaux_train <- read_excel(chemin, sheet = "DATA_2_TRAIN")
eaux_test <- read_excel(chemin, sheet = "DATA_2_TEST")

dim(eaux_train)
dim(eaux_test)
str(eaux_train)
table(eaux_train$TYPE)
