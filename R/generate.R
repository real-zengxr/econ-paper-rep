yaml_scalar <- function(x) {
  if (is.null(x) || !length(x)) return("Not yet specified")
  paste(unlist(x), collapse = "; ")
}

review_callouts <- function(manifest) {
  pending <- Filter(
    function(x) identical(x$status, "pending") || identical(x$status, "rejected"),
    manifest$review_items
  )
  if (!length(pending)) return(character())
  unlist(lapply(pending, function(item) c(
    "::: {.callout-warning collapse=\"false\"}",
    paste0("## Human review: ", item$label), "",
    paste0("Status: **", item$status, "**. Evidence: ", item$evidence %||% "not recorded", "."), "",
    paste0("Proposed value: ", item$proposed_value %||% "TBD"),
    ":::", ""
  )), use.names = FALSE)
}

chunk_lines <- function(code) {
  code <- unlist(code %||% character(), use.names = FALSE)
  if (!length(code)) "stop(\"No code was configured\")" else code
}

r_chunk <- function(label, code, eval_line = character(), include = TRUE) {
  c(
    "```{r}", paste0("#| label: ", label),
    if (!include) "#| include: false" else character(),
    eval_line, chunk_lines(code), "```", ""
  )
}

workflow_overview <- function() c(
  "# Research process and tool map", "",
  "This code-free overview shows how evidence, analysis, presentation, and verification connect. Package-specific helpers are listed again beside the code that uses them.", "",
  "```{mermaid}",
  "flowchart TD",
  "  A[Paper, supplement and author package] --> B[Import and verify files<br/>haven, readr, readxl and here]",
  "  B --> C[Confirm design and construct samples<br/>tidyverse + project helpers]",
  "  C --> D[Estimate models<br/>design-appropriate economics packages]",
  "  D --> E[Present tables and figures<br/>modelsummary, gt and ggplot2]",
  "  E --> F[Run robustness analyses<br/>alternative samples, controls and outcomes]",
  "  F --> G[Compare with published exhibits<br/>paperrep comparison helpers]",
  "  G --> H[Human review and replication audit<br/>Quarto + paperrep verification]",
  "```", "",
  "| Research task | Main tool | Responsibility |",
  "|---|---|---|",
  "| Project paths | `here` | Avoids manual working-directory changes |",
  "| Data import | `haven`, `readr`, `readxl`, `arrow` | Reads common author-data formats |",
  "| Wrangling | `dplyr`, `tidyr`, `purrr` | Creates documented samples and variables |",
  "| Estimation | `fixest`, `estimatr`, `stats` | Fits the confirmed empirical specification |",
  "| Marginal effects | `marginaleffects` | Converts nonlinear models to interpretable effects |",
  "| Regression tables | `modelsummary` | Reports estimates, uncertainty and significance stars |",
  "| Other tables | `gt` | Produces readable descriptive and audit tables |",
  "| Figures | `ggplot2` | Visualizes already-constructed data and model results |",
  "| Verification | `paperrep` + Quarto | Checks coverage, review gates and reproducible rendering |", "",
  "::: {.callout-note}",
  "## Human judgment remains required", "",
  "Treatment definitions, identifying assumptions, sample restrictions, model translations, and genuine discrepancies must be confirmed by a researcher. Automation records these decisions; it does not silently make them.",
  ":::", ""
)

regression_elements <- function(design) c(
  "| Element | Confirmed implementation |", "|---|---|",
  paste0("| Estimand | ", yaml_scalar(design$estimand), " |"),
  paste0("| Unit of analysis | ", yaml_scalar(design$unit_of_analysis), " |"),
  paste0("| Sample | ", yaml_scalar(design$sample), " |"),
  paste0("| Treatment | ", yaml_scalar(design$treatment), " |"),
  paste0("| Comparison group | ", yaml_scalar(design$comparison_group), " |"),
  paste0("| Outcomes | ", yaml_scalar(design$outcomes), " |"),
  paste0("| Model | ", yaml_scalar(design$model), " |"),
  paste0("| Covariates | ", yaml_scalar(design$covariates), " |"),
  paste0("| Fixed effects | ", yaml_scalar(design$fixed_effects), " |"),
  paste0("| Weights | ", yaml_scalar(design$weights), " |"),
  paste0("| Standard errors and clustering | ", yaml_scalar(design$inference), " |"),
  paste0("| Identifying assumption | ", yaml_scalar(design$identifying_assumption), " |")
)

default_analysis_sections <- function(manifest) {
  list(list(
    id = "main-results", title = "Main results", question = manifest$paper$question,
    wrangling_code = manifest$analysis$wrangling_code,
    model_code = manifest$analysis$model_code,
    exhibit_ids = vapply(manifest$exhibits %||% list(), `[[`, character(1), "id"),
    outcome_text = "Interpret the substantive result after inspecting the rendered output."
  ))
}

body_exhibit <- function(exhibit, eval_line) {
  id <- exhibit$id
  code <- exhibit$presentation_code %||% if (!is.null(exhibit$result_object)) {
    paste0("get(", deparse(exhibit$result_object), ")")
  } else {
    "stop(\"Map this exhibit to presentation code in replication.yml\")"
  }
  c(
    paste0("### ", exhibit$paper_label), "",
    if (!is.null(exhibit$paper_artifact)) paste0("[Open the original exhibit](", exhibit$paper_artifact, ").") else character(), "",
    paste0("**Aim.** ", exhibit$aim %||% "State what this exhibit contributes to the research question."), "",
    r_chunk(paste0("present-", id), code, eval_line),
    paste0("**Outcome.** ", exhibit$outcome_text %||% "Report the substantive finding without discussing replication differences."), ""
  )
}

analysis_section_text <- function(section, exhibits, eval_line) {
  selected <- Filter(function(x) x$id %in% (section$exhibit_ids %||% character()), exhibits)
  c(
    paste0("## ", section$title %||% section$id), "",
    section$question %||% "", "",
    "### Analysis step", "",
    r_chunk(paste0("wrangle-", section$id), section$wrangling_code, eval_line),
    r_chunk(paste0("model-", section$id), section$model_code, eval_line),
    unlist(lapply(selected, body_exhibit, eval_line = eval_line), use.names = FALSE),
    paste0("**Section conclusion.** ", section$outcome_text %||% "Summarize what this evidence establishes."), ""
  )
}

audit_exhibit <- function(exhibit, eval_line) {
  id <- exhibit$id
  if (identical(exhibit$kind, "table")) {
    return(c(
      paste0("## ", exhibit$paper_label), "",
      r_chunk(paste0("audit-", id), c(
        paste0("benchmark_path <- ", deparse(exhibit$benchmark_file %||% "TBD")),
        paste0("result_name <- ", deparse(exhibit$result_object %||% "TBD")),
        "if (benchmark_path != \"TBD\" && result_name != \"TBD\" && exists(result_name)) {",
        "  paper_values <- readr::read_csv(here::here(benchmark_path), show_col_types = FALSE)",
        "  replicated_values <- get(result_name)",
        paste0("  comparison <- compare_table(paper_values, replicated_values, key = \"term\", digits = ", exhibit$displayed_digits %||% 3L, ")"),
        "  gt::gt(comparison)",
        "} else {",
        "  knitr::asis_output(\"> [!WARNING] Exhibit mapping or benchmark values require human review.\")",
        "}"
      ), eval_line)
    ))
  }
  c(
    paste0("## ", exhibit$paper_label), "",
    "::: {.callout-warning}",
    "Compare underlying plot data when available. Otherwise record a documented visual review against the archived original.",
    ":::", "",
    if (!is.null(exhibit$paper_artifact)) paste0("![](", exhibit$paper_artifact, "){fig-alt=\"Extracted original figure\"}") else character(), ""
  )
}

qmd_text <- function(manifest) {
  design <- manifest$paper$empirical_design
  packages <- unlist(manifest$analysis$packages)
  review <- validate_manifest(manifest, require_confirmed = TRUE)
  analysis_eval <- if (review$valid) character() else "#| eval: false"
  sections <- manifest$analysis$sections %||% default_analysis_sections(manifest)
  exhibits <- manifest$exhibits %||% list()
  setup <- c(
    "# Reproducible setup", "", "## Packages and project helpers", "",
    r_chunk("setup", c(
      vapply(packages, function(x) paste0("library(", x, ")"), character(1)),
      "source(here::here(\"R\", \"helpers.R\"))"
    ), eval_line = analysis_eval)
  )
  body <- unlist(lapply(sections, analysis_section_text, exhibits = exhibits, eval_line = analysis_eval), use.names = FALSE)
  audit <- unlist(lapply(exhibits, audit_exhibit, eval_line = analysis_eval), use.names = FALSE)
  c(
    "---", "title: \"Replication Report\"", "format:", "  html:",
    "    toc: true", "    toc-depth: 3", "    code-fold: show", "    code-tools: true",
    "    embed-resources: false", "execute:", "  echo: true", "  warning: false",
    "  message: false", "  error: true", "---", "",
    "# Study overview", "", "## Citation", "", yaml_scalar(manifest$paper$citation), "",
    "## Question of interest", "", yaml_scalar(manifest$paper$question), "",
    "## Data sources", "", paste0("- ", yaml_scalar(manifest$paper$data_sources)), "",
    "## Empirical design", "", yaml_scalar(design$explanation), "",
    "### Regression elements", "", regression_elements(design), "",
    "## Presentation forms", "", paste0("- ", yaml_scalar(manifest$paper$presentation_forms)), "",
    review_callouts(manifest), workflow_overview(), setup,
    "# Empirical results", "",
    "Analysis, modeling, and presentation remain distinguishable below, but they are interleaved according to the paper's research argument.", "",
    body,
    "# Appendix: Replication audit", "",
    "Detailed original-versus-replicated comparisons are collected here so the body can focus on substantive outcomes.", "",
    audit,
    r_chunk("save-audit-results", c(
      "dir.create(here::here(\"derived\"), showWarnings = FALSE)",
      "if (exists(\"analysis_results\")) saveRDS(analysis_results, here::here(\"derived\", \"analysis-results.rds\"))"
    ), eval_line = analysis_eval, include = FALSE)
  )
}

project_helpers <- function() c(
  "# Project-local helpers. Keep paper-specific analysis code visible in replication.qmd.",
  "compare_table <- function(benchmark, replication, key, digits = 3L, exact = character()) {",
  "  joined <- merge(benchmark, replication, by = key, all = TRUE, suffixes = c(\"_paper\", \"_replicated\"))",
  "  joined$absolute_difference <- joined$value_replicated - joined$value_paper",
  "  joined$relative_difference <- joined$absolute_difference / abs(joined$value_paper)",
  "  exact_row <- if (length(exact)) joined[[key[[1]]]] %in% exact else rep(FALSE, nrow(joined))",
  "  matched <- ifelse(exact_row, joined$value_paper == joined$value_replicated, round(joined$value_paper, digits) == round(joined$value_replicated, digits))",
  "  joined$status <- ifelse(is.na(joined$value_paper) | is.na(joined$value_replicated), \"unverified\", ifelse(matched, \"match\", \"mismatch\"))",
  "  joined", "}", "",
  "read_analysis_results <- function() {",
  "  readRDS(here::here(\"derived\", \"analysis-results.rds\"))", "}"
)

write_renv_lock <- function(root, packages) {
  installed <- utils::installed.packages()
  available <- intersect(packages, rownames(installed))
  records <- lapply(available, function(package) list(
    Package = package, Version = unname(installed[package, "Version"]),
    Source = "Repository", Repository = "CRAN"
  ))
  names(records) <- available
  lock <- list(
    R = list(Version = as.character(getRversion()), Repositories = list(list(Name = "CRAN", URL = "https://cloud.r-project.org"))),
    Packages = records
  )
  write_utf8(jsonlite::toJSON(lock, pretty = TRUE, auto_unbox = TRUE), fs::path(root, "renv.lock"))
  setdiff(packages, available)
}

#' Generate the Quarto replication source
#' @param config Path to `replication.yml`.
#' @export
generate_project <- function(config) {
  config <- require_file(config, "Manifest")
  root <- fs::path_dir(config)
  manifest <- read_manifest(config)
  validation <- validate_manifest(manifest, require_confirmed = FALSE)
  if (!validation$valid) abort_paperrep(paste(validation$errors, collapse = "\n"))
  ensure_dir(fs::path(root, "derived"))
  ensure_dir(fs::path(root, "R"))
  write_utf8(qmd_text(manifest), fs::path(root, "replication.qmd"))
  write_utf8(project_helpers(), fs::path(root, "R", "helpers.R"))
  write_utf8(c("project:", "  type: default", "execute:", "  freeze: false"), fs::path(root, "_quarto.yml"))
  missing <- write_renv_lock(root, unlist(manifest$analysis$packages))
  if (length(missing)) {
    write_utf8(c("Install these packages before rendering:", paste0("- ", missing)), fs::path(root, "evidence", "missing-packages.txt"))
  }
  invisible(fs::path(root, "replication.qmd"))
}
