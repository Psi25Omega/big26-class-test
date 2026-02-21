library(testthat)
library(devtools)

devtools::load_all()

base_dir <- "tests/testthat/data"
datasets <- list.files(base_dir, pattern = "*.csv")
results_log <- data.frame(Dataset = datasets, Status = "Pending", Message = "", stringsAsFactors = FALSE)

for (idx in seq_along(datasets)) {
  i <- datasets[idx]
  # normalizePath converts "tests/testthat/data/file.csv"
  # into "C:/Users/You/Documents/Project/tests/testthat/data/file.csv"
  current_file <- normalizePath(file.path(base_dir, i))

  message("\n>>> STARTING TEST: ", current_file)

  TARGET_FILENAME <<- current_file

  tryCatch({
    test_results <- testthat::test_file("tests/testthat/test-CLASS_v3.R", reporter = "summary")
    results_log$Status[idx] <- "Success"
  }, error = function(e) {
    results_log$Status[idx] <- "Failed"
  })
}

message("\n--- ALL TESTS COMPLETE ---")
