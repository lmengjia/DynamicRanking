#' @title likelihood function of logistic decay Massey method
#'
#' @param par a parameter that influences the shape of the decay curve, ranging from 0 to 1. A higher value indicates that earlier fights have a greater impact on the ranking.
#' @param IA_data dataframe of interaction results, concluding winners and losers
#' @param number_interactions the number of interactions observed
#' @param return_likelihood (TRUE/FALSE)If TRUE, returns the value of the likelihood function; if FALSE, returns the individual ranking
#'
#' @returns value of the likelihood function or individual ranking
#' @keywords internal
massey_modle <- function(par, IA_data, number_interactions, return_likelihood = TRUE){
  sequence <- IA_data$time
  winners <- IA_data$winners
  losers <- IA_data$losers
  j <- 1-sequence/(number_interactions)
  b <- par
  weight <- 1 - 1 / (1 + exp(-1 * (j - b)))
  d <- data.frame(winners=winners,losers=losers,time=sequence,weight=weight)




  train_rows <- round(nrow(d) * 0.5)
  test_rows <- round(nrow(d) * 0.1)


  train_d1 <- d[1:train_rows, ]
  test_d1 <- d[(train_rows + 1):(train_rows + test_rows), ]
  train_d2 <- d[(test_rows+1):(train_rows+test_rows), ]
  test_d2 <- d[(train_rows+test_rows+1):(train_rows + 2*test_rows), ]
  train_d3 <- d[(2*test_rows+1):(train_rows + 2*test_rows), ]
  test_d3 <- d[(train_rows + 2*test_rows+1):(train_rows + 3*test_rows), ]
  train_d4 <- d[(3*test_rows+1):(train_rows + 3*test_rows), ]
  test_d4 <- d[(train_rows + 3*test_rows+1):(train_rows + 4*test_rows), ]
  train_d5 <- d[(4*test_rows+1):(train_rows + 4*test_rows), ]
  test_d5 <- d[(train_rows + 4*test_rows+1):(train_rows + 5*test_rows), ]


  if(return_likelihood){

    train_rank1 <- calculate_massey(train_d1);test_true1 <- 0
    train_rank2 <- calculate_massey(train_d2);test_true2 <- 0
    train_rank3 <- calculate_massey(train_d3);test_true3 <- 0
    train_rank4 <- calculate_massey(train_d4);test_true4 <- 0
    train_rank5 <- calculate_massey(train_d5);test_true5 <- 0

    for(i in 1:nrow(test_d1)){
      winner_rank <- train_rank1[test_d1$winners[i]]
      loser_rank <- train_rank1[test_d1$losers[i]]
      if(!is.na(winner_rank) && !is.na(loser_rank)){
        if(winner_rank < loser_rank){
          test_true1 <- test_true1 + 1
        }
      }
    }

    for(i in 1:nrow(test_d2)){
      winner_rank <- train_rank2[test_d2$winners[i]]
      loser_rank <- train_rank2[test_d2$losers[i]]
      if(!is.na(winner_rank) && !is.na(loser_rank)){
        if(winner_rank < loser_rank){
          test_true2 <- test_true2 + 1
        }
      }
    }

    for(i in 1:nrow(test_d3)){
      winner_rank <- train_rank3[test_d3$winners[i]]
      loser_rank <- train_rank3[test_d3$losers[i]]
      if(!is.na(winner_rank) && !is.na(loser_rank)){
        if(winner_rank < loser_rank){
          test_true3 <- test_true3 + 1
        }
      }
    }

    for(i in 1:nrow(test_d4)){
      winner_rank <- train_rank4[test_d4$winners[i]]
      loser_rank <- train_rank4[test_d4$losers[i]]
      if(!is.na(winner_rank) && !is.na(loser_rank)){
        if(winner_rank < loser_rank){
          test_true4 <- test_true4 + 1
        }
      }
    }

    for(i in 1:nrow(test_d5)){
      winner_rank <- train_rank5[test_d5$winners[i]]
      loser_rank <- train_rank5[test_d5$losers[i]]
      if(!is.na(winner_rank) && !is.na(loser_rank)){
        if(winner_rank < loser_rank){
          test_true5 <- test_true5 + 1
        }
      }
    }

    test_true <- (test_true1+test_true2+test_true3+test_true4+test_true5)/5
    return(-test_true)
  }
  if(!return_likelihood){
    massey <- calculate_massey(d,return_rank = F)
    return(massey)
  }
}
