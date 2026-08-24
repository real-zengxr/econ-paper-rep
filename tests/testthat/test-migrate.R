test_that("schema 2 migration is backed up and preserves analysis", {
  project <- withr::local_tempdir()
  path <- fs::path(project, "replication.yml")
  manifest <- list(schema_version = 2L, paper = list(), analysis = list(marker = "keep"),
                   exhibits = list(), review_items = list(), llm = list(provider = "none"))
  write_manifest(manifest, path)
  upgrade_manifest(path)
  upgraded <- read_manifest(path)
  expect_identical(upgraded$schema_version, 3L)
  expect_identical(upgraded$analysis$marker, "keep")
  expect_true(fs::file_exists(paste0(path, ".schema2.bak")))
  expect_null(upgraded$llm)
})
