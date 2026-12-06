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

#' Variance of the binomial distribution - sigma^2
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

#' Tells me if I should approximate (if asked)
#' @description
#' Describes how an approximations of the binomial distribution should be done
#' @param n the number of Bernoulli trials
#' @param p probability of success for a trial
#' @return a print statement of text
#' @export
#' 
should_I_approximate <- function(n,p)
{
  if(n > 30 && n*p < 5)
  {
    print("B(n,p) = P(np)")
  }
  else if(n > 30 && n*(1-p) < 5)
  {
    print("B(n,q) = P(nq)")
  }
  else if(n > 30 && n*p >= 5 && n*(1-p) >= 5)
  {
    print("B(n,p) = N(np,sqrt(npq))")
  }
  else
  {
    print("No need to approximate.")
  }
}


#Geometric
#Poisson - dpois(), ppois(3,lamdba) <=> P(x <= 3)


#Continuous:
#Uniform
#Normal
#qnorm, dnorm pnorm ()

#Standardisation #important maybe
#' Standardisation of normal distribution
#' @description
#' Standardises a normal random variable X into a standard normal variable
#' @param X a vector of the values of the normal standard variable we wish to standardise
#' @return Z a normal standard variable
#' @export
standardise <- function(X)
{
  m <- mean(X)
  sigma <- std_dev(X)
  val <- (X-m)/sigma
  return(val)
}

#Approximations of Poisson?

#Chi square
#dchisq()

#Student T 
#pt()

#Fisher-Snedecor
#qf()?
