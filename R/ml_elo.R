#' @title compute ranking of each individual using maximum likelihood Elo-rating
#' @description this function is used to compute ranking of each individual using maximum likelihood Elo-rating
#'
#' @param par a vector.parameters contain winning/losing shift coefficient k,and startvalue of each individual.
#' @param all_ids identity of each individual
#' @param fight dataframe of interaction results, concluding winners and losers
#' @param number_individuals the number of individuals concluded in rankings
#' @param customize_parameter (TRUE/FALSE)describing whether to customize parameters or not
#'
#' @returns a list which contain ranking of each individual after each interaction and optimized parameter
#' @export
#' @importFrom stats optim
#' @examples ml_elo(all_ids = paste("A", 1:25, sep = ""),
#'   fight = interaction_data,
#'   number_individuals = 25,
#'   customize_parameter = FALSE)
ml_elo <- function(par=NULL,all_ids,fight,number_individuals,customize_parameter = TRUE){

  rank_list <- list()
  if(customize_parameter){
    for(i in 1:nrow(fight)){
      rank_list[[i]] <- elo.modle3(par = par, IA_data=fight[1:i,], all_ids = all_ids, return_likelihood = FALSE)
    }
    return(rank_list)
  }

  if(!customize_parameter){
    res <- optim(par=c(100,rep(0,number_individuals)), elo.modle3, all_ids = all_ids, IA_data = fight,
                 return_likelihood=T, method='SANN', control = list(maxit = 10000, reltol=1e-5))
    k <- res$par[1]
    startvalue <- res$par[2:(number_individuals+1)]
    for(i in 1:nrow(fight)){
      rank_list[[i]] <- elo.modle3(par = c(k,startvalue), IA_data=fight[1:i,], all_ids = all_ids, return_likelihood = FALSE)
    }
    return(list(rank_list,k,startvalue))
  }
}
