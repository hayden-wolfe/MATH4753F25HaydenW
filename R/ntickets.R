#' Finding optimal tickets for an airline to sell
#'
#' @param N the number of seats on the plane
#' @param gamma the probability of overbooking, or "pain factor"
#' @param p the probability that someone shows up for their seat
#'
#' @returns Two plots (discrete and continuous) and a list of nd (optimal tickets found using discrete), nc (optimal tickets found using continuous), N, p, and gamma
#' @export
#'
#' @import stats
#'
#' @examples ntickets(N=400, gamma=0.02, p=0.95)
ntickets <- function(N = 300, gamma = 0.75, p = 0.97){
  # Create a discrete vector going from N to 1.1*N
  xd <- seq(floor(N), floor(N*1.1), by=1)
  # Create a more finely spaced vector for the continuous approximation
  xc <- seq(floor(N), floor(N*1.1), by=0.001)

  # Calculate using the binomial (discrete) distribution
  # pd <- pbinom(N, xd, p) -1 + gamma
  pd <- 1 - gamma - pbinom(N, xd, p)
  # Find index where f(n)=0, make sure to use absolute value!
  nd <- xd[which.min(abs(pd))]

  # Calculate using the normal (continuous) distribution
  # Define the mean and standard deviation for the normal approximation
  mu <- xc * p
  sigma <- sqrt(xc * p * (1 - p))
  # Calculate the probability using pnorm and a continuity correction (N + 0.5)
  pc <- 1 - gamma - pnorm(N + 0.5, mean = mu, sd = sigma)
  # Find the number of tickets that minimizes the difference for the continuous case
  nc <- xc[which.min(abs(pc))]

  # Plot both distributions in a 2x1 layout
  layout(matrix(c(1, 2), nrow = 2, ncol = 1))

  # Plot the discrete distribution first
  plot(xd, pd,
       type = "b",
       pch = 19,
       col = "blue",
       xlab = "n",
       ylab = "Objective",
       main = paste("Objective vs n to find optimal tickets sold\n (", nd, ") gamma=", gamma, " N=", N, "discrete"))
  # Add the horizontal border line
  abline(h = 0, col = "red")
  # Add vertical line at nd
  abline(v = nd, col = "red")

  # Plot the continuous distribution
  plot(xc, pc,
       type = "l",
       lwd = 2,
       xlab = "n",
       ylab = "Objective",
       main = paste("Objective vs n to find optimal tickets sold\n (", round(nc,5), ") gamma=", gamma, " N=", N, "continuous"))
  # Add the horizontal border line
  abline(h = 0, col = "blue")
  # Add vertical line at nc
  abline(v = nc, col = "blue")

  # Return list of variables
  list(nd = nd, nc = nc, N = N, p = p, gamma = gamma)
}
