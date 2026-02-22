#dynamic David's score
#' @title compute ranking of each individual using dynamic David's score
#' @description this function is used to compute ranking of each individual using dynamic David's score.
#'
#' @param fight dataframe of interaction results, concluding winners and losers
#' @param n The number of periods divided
#' @param number_individuals the number of individuals concluded in rankings
#' @returns a list which contain ranking of each individual in each period
#' @export
#'
#' @examples dynamic_ds(fight = interaction_data, number_individuals = 25)
dynamic_ds <- function(fight, n=NULL,number_individuals) {
  if (!all(c("winners","losers","time") %in% names(fight))) stop("The format of 'fight' is incorrect")
  fight <- fight[order(fight$time), ]
  if (is.null(n)) {
    n <- max(1L, floor(nrow(fight) / (10 * number_individuals)))
  }
  if (n <= 0 || n > nrow(fight)) stop("'n' out of range")
  message("The interactions are divided into ", n, " periods.")

  chunk_size  <- floor(nrow(fight) / n)
  remainder   <- nrow(fight) %% n
  idx_list    <- vector("list", n)
  start <- 1
  for (i in 1:n) {
    end <- start + chunk_size - 1 + (i <= remainder)
    idx_list[[i]] <- start:end
    start <- end + 1
  }

  D_matrices <- list()
  rank_list    <- list()

  for (t in 1:n) {
    current_fight <- fight[unlist(idx_list[1:t]), ]
    s  <- EloRating::creatematrix(winners=current_fight$winners,losers=current_fight$losers)
    n_matrix <- s + t(s)

    P <- matrix(0, nrow(s), ncol(s))
    P[n_matrix > 0] <- s[n_matrix > 0] / n_matrix[n_matrix > 0]

    D <- matrix(0, nrow(s), ncol(s))
    for (i in 1:nrow(s)) {
      for (j in 1:ncol(s)) {
        if (i == j) {
          D[i, j] <- 0
        } else {
          prev_D_value <- 0.5


          if (t > 1 &&
              length(D_matrices) >= t - 1 &&
              !is.null(D_matrices[[t - 1]]) &&
              i <= nrow(D_matrices[[t - 1]]) &&
              j <= ncol(D_matrices[[t - 1]])) {
            prev_D_value <- D_matrices[[t - 1]][i, j]
          }

          D[i, j] <- P[i, j] - (P[i, j] - prev_D_value) / (n_matrix[i, j] + 1)
        }
      }
    }
    D_matrices[[t]] <- D
    rownames(D) <- rownames(s)


    ids   <- rownames(D)
    w_vec <- rowSums(D)
    i_vec <- colSums(D)

    w2_vec <- numeric(length(ids))
    i2_vec <- numeric(length(ids))
    for (k in seq_along(ids)) {
      w2_vec[k] <- sum(D[k, ] * w_vec)
      i2_vec[k] <- sum(D[, k] * i_vec)
    }

    DS <- (w_vec + w2_vec) - (i_vec + i2_vec)
    names(DS) <- ids


    DS <- max(DS) - DS
    DS <- rank(DS[order(DS,decreasing = T)])
    DS <- DS[order(names(DS))]
    rank_list[[t]] <- DS
  }
  return(rank_list)
}
