test_that("Random Sanity Check Test", {

  data <- read.csv(TARGET_FILENAME)
  target_col <- "y"

  y <- as.numeric(data[[target_col]])
  X <- as.matrix(data[, !(names(data) %in% target_col)])

  N <- nrow(X)
  p <- ncol(X)

  start <- Sys.time()
  res <- CLEAR(X, y, nSample = 8192, nTimes = 20, k = 32768, early_exit = TRUE, th_1=1e-2, th_2=1/3)
  end <- Sys.time()

  expect_true(length(res$feature_counts) == p)

  print(res$feature_counts)
  cat("\nTime taken:", end - start, "\n")
  cat("R2:", res$r_squared, "\n", "MSE:", res$mse, "\n")

  beta_calc = res$beta
  beta_df <- c(filename = basename(TARGET_FILENAME), beta_calc)
  write.table(beta_df, file = "beta_calc.csv", sep = ",", append=TRUE, row.names = TRUE, col.names = NA)

  results_df <- data.frame(Early=res$exited, Time_Taken = end - start, R2 = res$r_squared, MSE = res$mse)
  write.table(results_df,
            file = "results_v3.csv", 
            append = TRUE, 
            sep = ",", 
            row.names = FALSE, 
            col.names = !file.exists("results_v3.csv")) 

})
