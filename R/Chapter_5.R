#Chapter 5 - Discrete and continuous probability distributions

#Discrete:
#Uniform
#Bernouli
#Binomial - dbinom()

#' Mean of the binomial distribution
#' @description
#' Calculates the expected value of the binomial distribution
#'
#' @param n the number of Bernoulli trials performed
#' @param p the probability of success for a trial
#' @return numeric value of the mean
#' @export
binom_mean <- function(n,p)
{
  return(n*p)
}

#' Variance of the binomial ditribution - sigma^2
#' @description
#' Calculates the value of the variance of the binomial distribution
#' @param n the number of Bernoulli trials performed
#' @param p probability of success for a trial
#' @return numeric value of variance
#' @export
binom_variance <- function(n,p)
{
  return(n*p*(1-p))
}


#Geometric
#Poisson - dpois()


#Continuous: