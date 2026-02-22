#' @title calculate ranking for given interaction results and weights
#'
#' @param d dataframe of interaction results, concluding winners, losers, time, and weight of each interaction
#' @param return_rank (TRUE/FALSE)If TRUE, returns ranking of each individual; if FALSE, returns the individual Massey score
#' @returns a vector which contain ranking of each individual
#' @keywords internal
#' @importFrom stats rnorm
calculate_massey <- function(d, return_rank = TRUE){
  mat <- EloRating::creatematrix(winners = d$winners,losers = d$losers)

  mat[which(rowSums(abs(mat)) == 0), ] <-
    mat[which(rowSums(abs(mat)) == 0), ] + rnorm(sum(rowSums(abs(mat)) == 0) * ncol(mat), 0, 0.0001)
  mat[, which(colSums(abs(mat)) == 0)] <-
    mat[, which(colSums(abs(mat)) == 0)] + rnorm(nrow(mat) * sum(colSums(abs(mat)) == 0), 0, 0.0001)

  all_id <- unique(c(d$winners, d$losers))
  M <- mat+t(mat)
  diagonal <- apply(M, 1, sum)
  M <- -1*M
  for(i in 1:dim(M)[1]){M[i,i] <- diagonal[i]}



  p <- rep(0,length(all_id))
  names(p) <- all_id

  for (i in 1:nrow(d)) {
    winner <- d$winners[i]
    loser <- d$losers[i]
    weight <- d$weight[i]


    p[winner] <- p[winner] + weight
    p[loser] <- p[loser] - weight
  }

  p <- p[colnames(M)]
  M[1,] <- 1; p[1] <- 0
  massey <- solve(M,p)
  if(!return_rank){
    return(massey)
  }
  if(return_rank){
    massey <- max(massey) - massey
    massey <- rank(massey[order(massey, decreasing=T)])
    massey <- massey[order(names(massey))]
    return(massey)
  }
}
