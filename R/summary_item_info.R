#' Summary of Expected Item Information
#'
#' @param result Output from expected_item_info()

summary_item_info <- function(result) {
  
  cat("IRT Item Information Summary\n")
  cat("Model:", result$model, "\n")
  cat("Number of items:", result$n_items, "\n")
  cat("Quadrature points:", length(result$theta_points), "\n\n")
  
  df <- data.frame(
    Item = seq_len(result$n_items),
    Expected_Info = result$expected_info,
    Max_Info = apply(result$info_curve, 1, max),
    Theta_Max = result$theta_points[apply(result$info_curve, 1, which.max)]
  )
  
  print(df)
  invisible(df)
}