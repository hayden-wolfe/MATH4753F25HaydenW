#' Title The probability that a number of people have the same birthday
#'
#' @param x a quantitative vector for number of people
#'
#' @returns A vector of probabilities that a particular number of people have the same birthday
#' @export
#'
#' @examples birthday(20:24)
birthday <- function(x) {
  1 - exp(lchoose(365,x) + lfactorial(x) - x*log(365))
}
