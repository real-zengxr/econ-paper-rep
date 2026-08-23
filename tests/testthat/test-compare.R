test_that("published rounding controls numeric matches", {
  expect_equal(compare_values("1.23", 1.234)$status, "match")
  expect_equal(compare_values("1.23", 1.236)$status, "mismatch")
  expect_equal(compare_values(100, 100, exact = TRUE)$status, "match")
})

test_that("non-numeric comparisons remain unverified", {
  expect_equal(compare_values("not reported", 1)$status, "unverified")
})

test_that("selected table rows require exact agreement", {
  paper <- data.frame(term = c("estimate", "N"), value = c(1.23, 100))
  replication <- data.frame(term = c("estimate", "N"), value = c(1.234, 100.1))
  result <- compare_table(paper, replication, "term", digits = 2, exact = "N")
  expect_equal(result$status[result$term == "estimate"], "match")
  expect_equal(result$status[result$term == "N"], "mismatch")
})
