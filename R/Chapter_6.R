#Chapter 6

#' unroll_data - vector expansion
#' @description 
#' Use when given absolute frequencies and the data seperately to get one data vector
#' @param X dataset assuming we have unique values
#' @param n_i absolute frequencies of the data from X
#' @return datavector
#' @export
unroll_data <- function(X,n_i)
{
  vec <- rep(X,n_i)
  return(vec)
}


#' Quasi-variance
#' @description Calculates the quasi-variance given a dataset
#' @param X dataset - a datavector
#' @param n_i frequencies of the data, if none are given NULL is assumed
#' @return numeric value : quasivariance
#' @export
quasi_var <- function(X,n_i=NULL)
{
  ret <- 0
  if(is.null(n_i))
  {
    m <- mean(X)
    val <- sum((X-m)^2)/(length(X)-1)
    ret <- val
  }
  else
  {
    K <- utility(X,n_i)
    ret <- quasi_var(K)
  }
  return(ret)
}

#' Welsh's approximation
#' @description
#' Calculates the Welsh's approximation for two given data vectors
#' @param A data vector
#' @param B data vector
#' @return numeric value of the approximation
#' @export

welsh_approx <- function(A,B)
{
  na <- length(A)
  nb <- length(B)
  
  sa <- var(A)
  sb <- var(B)
  
  d1 <- ((sa/na)^2)/(na+1)
  d2 <- ((sb/nb)^2)/(nb+1)
  num <- (sa/na + sb/nb)^2
  f <- num/(d1+d2)-2
  return(f)
}


#' Weighted mean of sample variances
#' @description
#' finds s_p^2
#' @param A data vector
#' @param B data vector
#' @return numeric value of s_p^2
#' @export
sp2 <- function(A,B)
{
  num <- (length(A)-1)*var(A)+(length(B)-1)*var(B)
  deno <- length(A)+length(B)-2
  val <- num/deno
  return(val)
}

#' Combine classes
#' @description
#' Ensures that all values are greater than or equal to 5 by default or any other set minimum
#' @param o observed frequencies
#' @param e expected frequencies
#' @param min_exp by default set to 5
#' @return a list with object o and e
#' @export
combine_classes <- function(o, e, min_exp = 5) {
  while (any(e < min_exp) && length(e) > 1) {
    i <- which(e < min_exp)[1]
    # Pick left neighbor if at the end, right if at the start, else smaller neighbor
    j <- if (i == length(e)) i - 1 else if (i == 1) i + 1 else if (e[i - 1] <= e[i + 1]) i - 1 else i + 1
    o[j] <- o[j] + o[i]
    e[j] <- e[j] + e[i]
    o <- o[-i]
    e <- e[-i]
  }
  list(o = o, e = e)
}

#' Non parametric goodness of fit test
#' @description
#' Tells whether to reject the null hypothesis
#' @param chih2 chi hat squared
#' @param chi2 chi squared
#' @return output text
#' @export
chichichi <- function(chih2,chi2)
{
if(chih2 >= chi2)
{
  print("We accept the alternative hypothesis")
}else{
  print("We fail to reject the null hypothesis")
}
}