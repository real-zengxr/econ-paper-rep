test_that("unsafe archive paths are rejected", {
  expect_error(validate_archive_entries(c("data/file.csv", "../outside.txt")), class = "paperrep_unsafe_archive")
  expect_silent(validate_archive_entries(c("data/file.csv", "code/main.R")))
})

test_that("package inventory classifies code and data", {
  root <- withr::local_tempdir()
  writeLines("x,y\n1,2", file.path(root, "data.csv"))
  writeLines("x <- 1", file.path(root, "main.R"))
  inventory <- inventory_package(root)
  expect_setequal(vapply(inventory, `[[`, character(1), "kind"), c("tabular data", "R code"))
})

