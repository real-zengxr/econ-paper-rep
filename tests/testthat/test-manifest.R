test_that("high-impact pending reviews block verification", {
  manifest <- list(
    schema_version = 1L, paper = list(), analysis = list(), exhibits = list(),
    review_items = list(list(id = "treatment", status = "pending", high_impact = TRUE))
  )
  expect_true(validate_manifest(manifest)$valid)
  checked <- validate_manifest(manifest, require_confirmed = TRUE)
  expect_false(checked$valid)
  expect_match(checked$errors, "treatment")
})

test_that("review item IDs must be unique", {
  item <- list(id = "same", status = "pending", high_impact = FALSE)
  manifest <- list(schema_version = 1L, paper = list(), analysis = list(), exhibits = list(), review_items = list(item, item))
  expect_false(validate_manifest(manifest)$valid)
})

test_that("schema 3 manifests are supported", {
  manifest <- list(schema_version = 3L, paper = list(), analysis = list(), exhibits = list(), review_items = list())
  expect_true(validate_manifest(manifest)$valid)
})
