#' Sample interaction data for dynamic dominance ranking
#'
#' A simulated dataset containing competitive interactions among 25 individuals,
#' used for demonstrating ranking calculation functions (Elo-rating, Massey, etc.)
#'
#' @format A data frame with 2,500 rows and 3 variables:
#' \describe{
#'   \item{winners}{Character. ID of the winning individual (e.g., "A1", "A2", ..., "A25")}
#'   \item{losers}{Character. ID of the losing individual (e.g., "A1", "A2", ..., "A25")}
#'   \item{time}{Numeric. Time point when the interaction occurred (range: 1-2500)}
#' }
#'
#' @source Simulated interaction data generated using a stochastic
#'   model based on individual ability differences
#'
#' @examples
#' head(interaction_data)
#' str(interaction_data)
"interaction_data"
