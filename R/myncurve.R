#' A normalized curve and probability
#'
#' @param mu mean
#' @param sigma standard deviation
#' @param a the bound for the probability calculation of P(X <= a)
#'
#' @returns A plot displaying the normalized curve and the shaded area between the curve and x-axis from -inf to x=a, and a list of the pertinent values
#' @export
#'
#' @import graphics
#' @import stats
#'
#' @examples myncurve(mu=10,sigma=5, a=6)
myncurve = function(mu, sigma, a){
  # Plot the curve
  x <- NULL # Initialized to get rid of global variable check
  curve(dnorm(x,mean=mu,sd=sigma), xlim = c(mu-3*sigma, mu + 3*sigma))

  # Plot the area between x=-inf and x=a
  # Note: for the purpose of the graph, substitute (mu-3*sigma) for -inf
  xcurve=seq(mu-3*sigma,a,length=1000)
  ycurve=dnorm(xcurve,mean=mu,sd=sigma)
  polygon(c(mu-3*sigma,xcurve,a),c(0,ycurve,0),col="Red")

  # Calculate P(X <= a)
  area = pnorm(a, mean=mu, sd=sigma)
  # You can round the answer to 4 decimal places by un-commenting the following line:
  # area = round(pnorm(a, mean=mu, sd=sigma), 4)

  # Return list of variables
  list(mu = mu, sigma = sigma, area = area)
}
