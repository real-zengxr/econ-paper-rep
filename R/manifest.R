first_nonempty_lines <- function(text_path, n = 6L) {
  lines <- trimws(readLines(text_path, warn = FALSE, encoding = "UTF-8"))
  utils::head(lines[nzchar(lines)], n)
}

review_item <- function(id, label, proposal = "TBD", evidence = NULL, high_impact = TRUE) {
  list(
    id = id,
    label = label,
    proposed_value = proposal,
    evidence = evidence,
    high_impact = high_impact,
    status = "pending",
    reviewer_note = ""
  )
}

manifest_template <- function(project_dir, paper_meta, inventory) {
  text_path <- fs::path(project_dir, "evidence", "paper", "paper-text.txt")
  front <- first_nonempty_lines(text_path)
  data_files <- vapply(Filter(function(x) grepl("data$", x$kind), inventory), `[[`, character(1), "path")
  exhibits <- lapply(paper_meta$exhibits, function(x) list(
    id = x$id,
    paper_label = x$caption,
    kind = x$kind,
    page = x$page,
    paper_artifact = paste0("evidence/paper/exhibits/", x$id, "-page.png"),
    benchmark_file = if (x$kind == "table") paste0("evidence/paper/exhibits/", x$id, "-candidate.csv") else NULL,
    result_object = NULL,
    aim = "TBD - explain what this exhibit contributes to the research question",
    presentation_code = list("stop(\"Human review required: map the presentation code\")"),
    outcome_text = "TBD - report the substantive result without discussing replication differences",
    displayed_digits = 3L,
    comparison = if (x$kind == "table") "rounding" else "visual",
    status = "unmapped"
  ))
  list(
    schema_version = 3L,
    project = list(root = ".", generated_at = format(Sys.time(), tz = "UTC", usetz = TRUE)),
    inputs = list(
      paper = "inputs/paper.pdf",
      author_package = "inputs/author-package",
      immutable = TRUE
    ),
    agent = list(provider = "codex_cli", auth = "chatgpt", mode = "manual", session_id = NULL),
    privacy = list(codex_full_project_access = FALSE, consented_at = NULL),
    pipeline = list(status = "initialized", current_stage = "intake"),
    paper = list(
      citation = paste(front, collapse = " "),
      question = "TBD - state the causal or descriptive question",
      data_sources = as.list(paste0("inputs/author-package/", data_files)),
      empirical_design = list(
        explanation = "TBD - explain why the design identifies the quantity of interest",
        estimand = "TBD",
        unit_of_analysis = "TBD",
        sample = "TBD",
        treatment = "TBD",
        comparison_group = "TBD",
        outcomes = list("TBD"),
        model = "TBD",
        covariates = list("TBD"),
        fixed_effects = "TBD or none",
        weights = "TBD or none",
        inference = "TBD - standard errors and clustering",
        identifying_assumption = "TBD"
      ),
      presentation_forms = unique(vapply(exhibits, `[[`, character(1), "kind"))
    ),
    analysis = list(
      input_data = if (length(data_files)) paste0("inputs/author-package/", data_files[[1]]) else "TBD",
      packages = c("tidyverse", "here", "fixest", "modelsummary", "gt"),
      sections = list(list(
        id = "main-results",
        title = "Main results",
        question = "TBD - state the purpose of this stage of the analysis",
        wrangling_code = list("# Prepare only the sample and variables needed in this section", "stop(\"Human review required: implement data wrangling\")"),
        model_code = list("# Fit the confirmed specification and create named result objects", "stop(\"Human review required: implement the model\")"),
        exhibit_ids = vapply(exhibits, `[[`, character(1), "id"),
        outcome_text = "TBD - summarize what this section establishes"
      ))
    ),
    exhibits = exhibits,
    review_items = list(
      review_item("citation", "Citation", paste(front, collapse = " "), "Paper front matter", FALSE),
      review_item("research-question", "Question of interest", evidence = "Paper abstract and introduction"),
      review_item("data-provenance", "Data sources and author files", evidence = "Author-package inventory"),
      review_item("treatment", "Treatment and comparison group", evidence = "Empirical-design section"),
      review_item("estimand-model", "Estimand and model specification", evidence = "Methods and author scripts"),
      review_item("inference", "Weights, standard errors, and clustering", evidence = "Table notes and author scripts"),
      review_item("exhibit-mapping", "Paper-to-replication exhibit mapping", evidence = "Extracted captions and output-producing scripts")
    )
  )
}

#' Read a replication manifest
#' @param path Path to a YAML replication manifest.
#' @export
read_manifest <- function(path) yaml::read_yaml(path)

write_manifest <- function(manifest, path) {
  write_utf8(yaml::as.yaml(manifest, indent.mapping.sequence = TRUE), path)
}

#' Validate manifest structure and review gates
#' @param manifest Parsed replication manifest.
#' @param require_confirmed Whether high-impact decisions and exhibit mappings
#'   must be resolved.
#' @export
validate_manifest <- function(manifest, require_confirmed = FALSE) {
  errors <- character()
  for (field in c("schema_version", "paper", "analysis", "exhibits", "review_items")) {
    if (is.null(manifest[[field]])) errors <- c(errors, paste("Missing top-level field:", field))
  }
  schema <- manifest$schema_version %||% 1L
  if (!schema %in% c(1L, 2L, 3L)) errors <- c(errors, paste("Unsupported manifest schema version:", schema))

  sections <- manifest$analysis$sections %||% list()
  if (length(sections)) {
    section_ids <- vapply(sections, function(x) x$id %||% "", character(1))
    if (any(!nzchar(section_ids))) errors <- c(errors, "Every analysis section must have an ID")
    if (anyDuplicated(section_ids)) errors <- c(errors, "Analysis section IDs must be unique")
    exhibit_ids <- vapply(manifest$exhibits %||% list(), function(x) x$id %||% "", character(1))
    referenced <- unlist(lapply(sections, function(x) x$exhibit_ids %||% character()), use.names = FALSE)
    unknown <- setdiff(referenced, exhibit_ids)
    if (length(unknown)) errors <- c(errors, paste("Analysis sections reference unknown exhibits:", paste(unknown, collapse = ", ")))
  }
  items <- manifest$review_items %||% list()
  duplicate_ids <- duplicated(vapply(items, function(x) x$id %||% "", character(1)))
  if (any(duplicate_ids)) errors <- c(errors, "Review item IDs must be unique")
  valid_status <- c("pending", "confirmed", "rejected", "not_applicable")
  bad_status <- vapply(items, function(x) !(x$status %||% "pending") %in% valid_status, logical(1))
  if (any(bad_status)) errors <- c(errors, "Review item status must be pending, confirmed, rejected, or not_applicable")
  if (require_confirmed) {
    unresolved <- vapply(items, function(x) isTRUE(x$high_impact) && !identical(x$status, "confirmed") && !identical(x$status, "not_applicable"), logical(1))
    if (any(unresolved)) {
      errors <- c(errors, paste("Unresolved high-impact reviews:", paste(vapply(items[unresolved], `[[`, character(1), "id"), collapse = ", ")))
    }
    unmapped <- vapply(manifest$exhibits %||% list(), function(x) !identical(x$status, "mapped"), logical(1))
    if (any(unmapped)) errors <- c(errors, "Every extracted exhibit must be mapped before verification")
  }
  structure(list(valid = !length(errors), errors = errors), class = "paperrep_validation")
}
