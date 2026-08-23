test_that("generated QMD follows the research narrative", {
  root <- withr::local_tempdir()
  manifest <- list(
    schema_version = 1L,
    paper = list(
      citation = "Doe (2025)", question = "Does treatment change y?", data_sources = list("data.csv"),
      empirical_design = list(estimand = "ATE", unit_of_analysis = "person", sample = "adults", treatment = "offer", comparison_group = "no offer", outcomes = list("y"), model = "OLS", fixed_effects = "none", weights = "none", inference = "robust SE"),
      presentation_forms = list("table")
    ),
    analysis = list(packages = list("tidyverse"), wrangling_code = list("analysis_data <- tibble::tibble(y = 1)"), model_code = list("analysis_results <- tibble::tibble(term = 'x', value = 1)")),
    exhibits = list(), review_items = list()
  )
  config <- file.path(root, "replication.yml")
  writeLines(yaml::as.yaml(manifest), config)
  qmd <- generate_project(config)
  text <- paste(readLines(qmd), collapse = "\n")
  expect_match(text, "Research process and tool map")
  expect_match(text, "Regression elements")
  expect_match(text, "Empirical results")
  expect_match(text, "Appendix: Replication audit")
  expect_false(grepl("Part I|Part II", text))
  expect_length(lint_research_narrative(qmd), 0L)
})

test_that("pending reviews make proposed analysis code non-executable", {
  manifest <- list(
    schema_version = 1L,
    paper = list(
      citation = "Draft", question = "TBD", data_sources = list(),
      empirical_design = list(estimand = "TBD", unit_of_analysis = "TBD", sample = "TBD", treatment = "TBD", comparison_group = "TBD", outcomes = list("TBD"), model = "TBD", fixed_effects = "TBD", weights = "TBD", inference = "TBD"),
      presentation_forms = list()
    ),
    analysis = list(packages = list("tidyverse"), wrangling_code = list("dangerous_call()"), model_code = list("another_call()")),
    exhibits = list(),
    review_items = list(list(id = "treatment", label = "Treatment", status = "pending", high_impact = TRUE, evidence = "paper"))
  )
  text <- paste(qmd_text(manifest), collapse = "\n")
  expect_gte(length(gregexpr("#| eval: false", text, fixed = TRUE)[[1]]), 3L)
})

test_that("presentation linter rejects model fitting in display chunks", {
  qmd <- withr::local_tempfile(fileext = ".qmd")
  writeLines(c(
    "# Research process and tool map", "# Empirical results", "```{r}",
    "#| label: present-table-1", "fit <- lm(y ~ x, data)", "```",
    "# Appendix: Replication audit"
  ), qmd)
  expect_match(lint_research_narrative(qmd), "model operation")
})

test_that("comparison details are restricted to the audit appendix", {
  qmd <- withr::local_tempfile(fileext = ".qmd")
  writeLines(c(
    "# Research process and tool map", "# Empirical results", "```{r}",
    "#| label: audit-table-1", "x <- 1", "```", "# Appendix: Replication audit"
  ), qmd)
  expect_match(lint_research_narrative(qmd), "only in the audit appendix")
})
