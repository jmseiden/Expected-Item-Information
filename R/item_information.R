#' Item Information Function
#' Calculate information at specific ability levels

item_information <- function(theta, a, b, c = 0, model = "2PL") {
  
  # Probability of correct response (IRT 2PL/3PL)
  z <- a * (theta - b)
  P <- c + (1 - c) / (1 + exp(-z))
  
  # Derivative of P with respect to theta
  Q <- 1 - P
  dP <- a * (1 - c) * P * Q / (1 - c)^2
  
  # Information function: I(θ) = (dP/dθ)² / (P*Q)
  info <- (dP^2) / (P * Q)
  
  # Handle edge cases (P → 0 or P → 1)
  info[P < 0.001 | P > 0.999] <- 0
  
  info
}