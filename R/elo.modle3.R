#' @title likelihood function of maximum likelihood Elo-rating
#'
#' @param par a vector.parameters contain winning/losing shift coefficient k,and startvalue of each individual.
#' @param IA_data dataframe of interaction results, concluding winners and losers
#' @param all_ids identity of each individual
#' @param return_likelihood (TRUE/FALSE)If TRUE, returns the value of the likelihood function; if FALSE, returns the individual Elo-rating
#'
#' @returns value of the likelihood function or individual Elo-rating
#' @keywords internal
elo.modle3 <- function(par, IA_data, all_ids, return_likelihood = TRUE)
{
  k <- log(par[1])
  init_elo <- par[2:length(par)]
  if (!return_likelihood) IA_data$elo_l_before <- IA_data$elo_w_before <- IA_data$elo_l_after <-
    IA_data$elo_w_after <- NA
  currentELO <- c(init_elo)
  names(currentELO) <- all_ids
  L <- 0
  for(i in 1:nrow(IA_data))
  {
    ind1 <- which(names(currentELO)==IA_data$winners[i])
    ind2 <- which(names(currentELO)==IA_data$losers[i])
    if (!return_likelihood)
    {
      IA_data$elo_w_before[i] <- currentELO[ind1]
      IA_data$elo_l_before[i] <- currentELO[ind2]
    }
    p_win <- 1/(1+exp(-0.01*(currentELO[ind1] - currentELO[ind2])))
    currentELO[ind1] <- currentELO[ind1] + exp(k) * (1 - p_win) # new Elo score of the Winner
    currentELO[ind2] <- currentELO[ind2] - exp(k) * (1 - p_win) # new Elo score of the Loser
    if (!return_likelihood)
    {
      IA_data$elo_w_after[i] <- currentELO[ind1]
      IA_data$elo_l_after[i] <- currentELO[ind2]
    }
    L <- L + log(p_win)
  }
  if (return_likelihood) return(-1*L)
  else return(currentELO)
}
