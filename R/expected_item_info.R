#' Calculate Expected Item Information
#'
#' This function calculates the expected item information for a set of item
#' parameters generated with a 1, 2, or 3 parameter logistic model. As inputs,
#' the function requires either an ltm model object or a dataframe of item a, b,
#' and (optionally) c parameters. By default, the EEI is calculated for a
#' respondent population of N(0,1), but this can be changed.
#'
#' @param ltm_model An IRT model fit with the ltm package
#' @param params  A dataframe with columns
#'                  'item' the name of the item
#'                  'a' (discrimination)
#'                  'b' (difficulty)
#'                  'c' (guessing) for guessing parameter (optional).
#' @param dist_name Type of distribution for examinee ability: "norm" (default), "unif", "lnorm", etc.
#' @param dist_params List of distribution parameters for examinee ability: (e.g., list(mean=0, sd=1) (default))
#' @param n_points Number of quadrature points along the distribution (default = 1000)
#' @param model IRT model: "2PL" (default), "1PL", or "3PL"
#' @import dplyr
#' @import ltm
#'
#' @return A list containing:
#'   - expected_info: Expected information for each item
#'   - theta_points: Quadrature points
#'   - weights: Integration weights
#'   - info_curve: Information values at each theta point
#'
#' @examples
#' params <- data.frame(a = c(1.2, 0.8), b = c(-0.5, 0.5))
#' result <- expected_item_info(params = params)
#' result$expected_info

#' @export
expected_item_info <- function(
    ltm_model = NA,
    params = NA,
    dist_name = "norm",
    dist_params = list(mean = 0, sd = 1),
    n_points = 1000,
    model = "2PL") {

  # Validate inputs and create item parameters dataframe
  if (hasArg(ltm_model)) {
    params <- coef.ltm(ltm_model) |>
      as.data.frame() |>
      rename(a = Dffclt,
             b = Dscrmn,
             item =  row.names(ltm_model))
  } else {
    if (!all(c("a", "b") %in% names(params))) {
      stop("params must contain 'a' and 'b' columns")
    }

    if (model == "3PL" && !("c" %in% names(params))) {
      stop("3PL model requires 'c' column in params")
    }
  }

  # Generate quadrature points and weights based on distribution
  quad_result <- generate_quadrature(dist_name, dist_params, n_points)
  theta <- quad_result$points
  weights <- quad_result$weights

  # Calculate information function for each item at each theta point
  n_items <- nrow(params)
  info_matrix <- matrix(0, nrow = n_items, ncol = n_points)

  for (i in seq_len(n_items)) {
    a <- params$a[i]
    b <- params$b[i]
    c <- if ("c" %in% names(params)) params$c[i] else 0

    info_matrix[i, ] <- item_information(
      theta, a, b, c, model
    )
  }

  # Calculate expected information (integrate over distribution)
  expected_info <- rowSums(info_matrix * matrix(weights,
                                                nrow = n_items,
                                                ncol = n_points,
                                                byrow = TRUE))

  list(
    expected_info = expected_info,
    theta_points = theta,
    weights = weights,
    info_curve = info_matrix,
    model = model,
    n_items = n_items
  )
}
