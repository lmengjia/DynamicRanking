#' @title compute ranking of each individual using logistic decay Massey method
#' @description this function is used to compute ranking of each individual using logistic decay Massey method.
#'
#' @param par a parameter that influences the shape of the decay curve, ranging from 0 to 1. A higher value indicates that earlier fights have a greater impact on the ranking.
#' @param fight dataframe of interaction results, concluding winners and losers
#' @param number_individuals the number of individuals concluded in rankings
#' @param number_interactions the number of interactions among these individuals
#' @param customize_parameter (TRUE/FALSE)describing whether to customize parameter or not
#'
#' @returns a list which contain ranking of each individual and optimized parameter
#' @export
#' @importFrom stats optim
#' @examples modified_massey(fight = interaction_data,
#'  number_individuals = 25,
#'  number_interactions = 2500,
#'  customize_parameter = FALSE)
modified_massey <- function(par=NULL,fight,number_individuals,number_interactions,customize_parameter = TRUE){

  rank_list <- list()
  for (t in 1:nrow(fight)) {
    seen <- unique(c(fight$winners[1:t], fight$losers[1:t]))
    if (length(seen) == number_individuals) {
      t0 <- t
      break
    }
  }

  if(!customize_parameter){
    res <- optim(par=0.5, massey_modle, IA_data = fight, number_interactions = number_interactions, return_likelihood=T,
                 method = 'Brent', lower=0,upper=1,control = list(maxit = 10000,reltol=exp(-10)))
    b <- res$par
    for(i in (t0+1):nrow(fight)){
      rank_list[[i-t0]] <- massey_modle(par=b,IA_data = fight[1:i,], number_interactions = number_interactions, return_likelihood=FALSE)
    }
    message("Rankings calculated starting from interaction ", t0 + 1, ".")
    return(list(rank_list,b))
    }

  if(customize_parameter){
    for(i in (t0+1):nrow(fight)){
      rank_list[[i-t0]] <- massey_modle(par=par,IA_data = fight[1:i,], number_interactions = number_interactions, return_likelihood=FALSE)
    }
    message("Rankings calculated starting from interaction ", t0 + 1, ".")
    return(rank_list)
    }

}
