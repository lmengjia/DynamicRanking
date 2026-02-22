#' @title compute ranking of each individual using Bayesian Elo-rating
#' @description this function is used to compute ranking of each individual using Bayesian Elo-rating
#'
#' @param par a vector.parameters contain winning/losing shift coefficient k,and startvalue of each individual.
#' @param fight dataframe of interaction results, concluding winners and losers
#' @param all_ids identity of each individual
#' @param number_individuals the number of individuals concluded in rankings
#' @param customize_parameter (TRUE/FALSE)describing whether to customize parameters or not
#'
#' @returns a list which contain ranking of each individual after each interaction and optimized parameter
#' @export
#'
#' @examples by_elo(fight = interaction_data,
#'   all_ids = paste("A", 1:25, sep = ""),
#'   number_individuals = 25,
#'   customize_parameter = FALSE)

by_elo <- function(par=NULL,fight,all_ids,number_individuals,customize_parameter = TRUE){
  d <- fight
  ago <- matrix(0,nrow = nrow(d),ncol = number_individuals)
  colnames(ago) <- all_ids
  unique_ids <- unique(c(d$inners, d$losers))
  d$winners_int <- match(d$winners, unique_ids)
  d$losers_int <- match(d$losers, unique_ids)
  for(i in 1:nrow(d)){
    ago[i,d$winners[i]] <- 1
    ago[i,d$losers[i]] <- 1
  }
  data_list <- list(
    N = nrow(d),
    K = number_individuals,
    Ai =d$winners_int,
    Bi = d$losers_int,
    presence = ago,
    y = rep(1, nrow(d)),
    delta = 0.01
  )


  model <- rstan::stan_model(model_code =  "functions {
  real[] ProbFunction(real[] EloStart, real k, matrix presence, int N, int K,
                      int[] Ai, int[] Bi, real delta) {
    real result[N];
    real toAdd;
    vector[K] EloNow;
    for (j in 1:K) {
      EloNow[j] = EloStart[j];
    }
    for (i in 1:N) {
      EloNow = EloNow - dot_product(row(presence,i),EloNow)/sum(row(presence,i));
      result[i] = 1/(1 + exp(delta * (EloNow[Bi[i]] - EloNow[Ai[i]])));
      toAdd = (1 - result[i]) * k;
      EloNow[Ai[i]] = EloNow[Ai[i]] + toAdd;
      EloNow[Bi[i]] = EloNow[Bi[i]] - toAdd;
    }
    return result;
  }
}
data {
  int<lower=1> N; // number of encounters
  int<lower=1> K; // number of individuals
  int<lower=1> Ai[N]; // winner's index
  int<lower=1> Bi[N]; // losers's index
  matrix[N, K] presence;
  int<lower=0> y[N]; // always 1
  real<lower=0> delta; // Elo-rating difference factor
}
parameters {
  real EloStart_raw[K];
  real<lower=0.0> k_raw;
  real<lower=0.0> sigma_raw;
}
transformed parameters {
  real EloStart[K];
  real<lower=0.0> k;
  for (i in 1:K) {
    EloStart[i] = EloStart_raw[i] - mean(EloStart_raw);
  }
  for (i in 1:K) {
    EloStart[i] = EloStart[i]/delta;
  }
  k = k_raw/delta;
}
model {
  k_raw ~ normal(0, 1);
  sigma_raw ~ normal(0, 1);
  EloStart_raw ~ normal(0, sigma_raw);
  y ~ bernoulli(ProbFunction(EloStart, k, presence, N, K, Ai, Bi, delta));
}
generated quantities{
  real<lower=0.0> sigma;
  sigma = sigma_raw/delta;
}")

  rank_list <- list()
  if(customize_parameter){
    for(i in 1:nrow(fight)){
      rank_list[[i]] <- elo.modle3(par = par, IA_data = fight[1:i,], all_ids = all_ids, return_likelihood = F)
      }
    return(rank_list)
  }


  if(!customize_parameter){
    fit <- rstan::sampling(model, data = data_list, chains = 4, iter = 2000)
    posterior_samples <- rstan::extract(fit)
    EloStart_mean <- colMeans(posterior_samples$EloStart)
    k_mean <- mean(posterior_samples$k)
    results_vector <- c(k_mean, EloStart_mean)
    for(i in 1:nrow(fight)){
      rank_list[[i]] <- elo.modle3(par = results_vector, IA_data = fight[1:i,], all_ids = all_ids, return_likelihood = F)
    }
    return(list(rank_list,k_mean,EloStart_mean))
  }
}

