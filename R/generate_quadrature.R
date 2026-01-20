#' Generate Quadrature Points and Weights
#'
#' Creates integration points for numerical integration

generate_quadrature <- function(dist_name, dist_params, n_points) {
  
  # Create equally-spaced points based on cumulative distribution
  cum_probs <- seq(0.0001, 0.9999, length.out = n_points)
  
  # Get quantiles (points)
  q_func <- paste0("q", dist_name)
  if (!exists(q_func)) {
    stop(paste("Distribution", dist_name, "not recognized"))
  }
  
  points <- do.call(q_func, c(list(cum_probs), dist_params))
  
  # Density-based weights (normalized)
  d_func <- paste0("d", dist_name)
  densities <- do.call(d_func, c(list(points), dist_params))
  weights <- densities / sum(densities)
  
  list(points = points, weights = weights)
}