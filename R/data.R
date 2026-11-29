#' Brandy data: training sample
#'
#' Training sample of the "eaux-de-vie" (fruit brandies) data used in the book
#' by Ricco Rakotomalala on predictive linear discriminant analysis.
#' 52 brandies are described by the concentrations of 8 chemical compounds
#' and belong to one of 3 types. The results of the book on these data are
#' used to validate the computations of the package.
#'
#' @format A data frame with 52 rows and 9 variables:
#' \describe{
#'   \item{TYPE}{Factor, type of brandy (target variable):
#'     \code{KIRSCH}, \code{MIRAB} or \code{POIRE}.}
#'   \item{MEOH, ACET, BU1, BU2, ISOP, MEPR, PRO1, ACAL}{Numeric,
#'     concentrations of chemical compounds (abbreviations of the source data).}
#' }
#' @source Rakotomalala R., \emph{Pratique de l'Analyse Discriminante Lineaire},
#'   Universite Lumiere Lyon 2. Data file \code{Data_Illustration_Livre_ADL.xlsx},
#'   sheet \code{DATA_2_TRAIN}.
#' @seealso \code{\link{eaux_test}} for the test sample.
#' @examples
#' head(eaux_train)
#' table(eaux_train$TYPE)
"eaux_train"

#' Brandy data: test sample
#'
#' Test sample of the "eaux-de-vie" (fruit brandies) data: 50 brandies,
#' with the same variables as \code{\link{eaux_train}}. It is used to
#' evaluate the predictions of a model fitted on \code{eaux_train}.
#'
#' @format A data frame with 50 rows and 9 variables, with the same structure
#'   as \code{\link{eaux_train}}. The levels of \code{TYPE} are the same
#'   as in the training sample.
#' @source Rakotomalala R., \emph{Pratique de l'Analyse Discriminante Lineaire},
#'   Universite Lumiere Lyon 2. Data file \code{Data_Illustration_Livre_ADL.xlsx},
#'   sheet \code{DATA_2_TEST}.
#' @seealso \code{\link{eaux_train}} for the training sample.
#' @examples
#' dim(eaux_test)
#' table(eaux_test$TYPE)
"eaux_test"