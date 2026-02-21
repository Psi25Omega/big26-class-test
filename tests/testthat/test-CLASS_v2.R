test_that("Random Sanity Check Test", {

  data <- read.csv("power_train.csv")
  target_col <- "Total_Power"

  y <- as.numeric(data[[target_col]])
  X <- as.matrix(data[, !(names(data) %in% target_col)])

  N <- nrow(X)
  p <- ncol(X)

  start <- Sys.time()
  res <- CLASS3(X, y, nSample = 1000, nTimes = 20, k = 5000, early_exit = TRUE)
  end <- Sys.time()

  expect_true(length(res$feature_counts) == p)

  print(res$feature_counts)
  cat("\nTime taken:", end - start, "\n")
  cat("R2:", res$r_squared, "\n", "MSE:", res$mse, "\n")

  # Add them to a results file
  results_df <- data.frame(Early=res$exited, Time_Taken = end - start, R2 = res$r_squared, MSE = res$mse)
  write.table(results_df,
            file = "results_v3.csv",
            append = TRUE,
            sep = ",",
            row.names = FALSE,
            col.names = !file.exists("results_v3.csv"))

})
