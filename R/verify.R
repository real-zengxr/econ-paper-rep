forbidden_presentation_patterns <- function() c(
  "inputs/author-package", "here::here\\s*[(]\\s*[\"']inputs[\"']",
  "feols\\s*[(]", "lm\\s*[(]", "glm\\s*[(]", "ivreg\\s*[(]", "estimatr::"
)

presentation_chunks <- function(lines) {
  starts <- grep("^#\\| label: present-", lines)
  lapply(starts, function(start) {
    end_candidates <- which(seq_along(lines) > start & lines == "```")
    end <- if (length(end_candidates)) end_candidates[[1]] else length(lines)
    paste(lines[start:end], collapse = "\n")
  })
}

lint_research_narrative <- function(qmd) {
  lines <- readLines(qmd, warn = FALSE)
  text <- paste(lines, collapse = "\n")
  errors <- character()
  required <- c("# Research process and tool map", "# Empirical results", "# Appendix: Replication audit")
  missing <- required[!vapply(required, grepl, logical(1), x = text, fixed = TRUE)]
  if (length(missing)) errors <- c(errors, paste("QMD is missing required section:", missing))

  appendix <- match("# Appendix: Replication audit", lines)
  if (!is.na(appendix)) {
    body <- lines[seq_len(max(1L, appendix - 1L))]
    if (any(grepl("^#\\| label: (audit|compare)-", body))) {
      errors <- c(errors, "Detailed replication comparisons must appear only in the audit appendix")
    }
  }

  chunks <- presentation_chunks(lines)
  patterns <- forbidden_presentation_patterns()
  for (chunk in chunks) {
    hits <- patterns[vapply(patterns, grepl, logical(1), x = chunk, perl = TRUE)]
    if (length(hits)) {
      errors <- c(errors, paste("Presentation chunk contains raw-data/model operation:", paste(hits, collapse = ", ")))
    }
  }
  unique(errors)
}

# Backward-compatible internal alias.
lint_visualization_boundary <- lint_research_narrative

verify_exhibit_files <- function(manifest, root) {
  errors <- character()
  for (item in manifest$exhibits %||% list()) {
    artifact <- item$paper_artifact %||% ""
    if (!nzchar(artifact) || !fs::file_exists(fs::path(root, artifact))) {
      errors <- c(errors, paste("Missing paper artifact for", item$id))
    }
    if (identical(item$kind, "table") && identical(item$status, "mapped")) {
      benchmark <- item$benchmark_file %||% ""
      if (!nzchar(benchmark) || !fs::file_exists(fs::path(root, benchmark))) {
        errors <- c(errors, paste("Missing benchmark file for", item$id))
      }
    }
  }
  errors
}

#' Verify review gates, boundaries, files, and optional rendering
#' @param config Path to `replication.yml`.
#' @param render Whether to run a temporary Quarto render after structural checks.
#' @export
verify_project <- function(config, render = TRUE) {
  config <- require_file(config, "Manifest")
  root <- fs::path_dir(config)
  manifest <- read_manifest(config)
  validation <- validate_manifest(manifest, require_confirmed = TRUE)
  errors <- validation$errors
  qmd <- fs::path(root, "replication.qmd")
  if (!fs::file_exists(qmd)) errors <- c(errors, "replication.qmd has not been generated")
  if (fs::file_exists(qmd)) errors <- c(errors, lint_research_narrative(qmd))
  errors <- c(errors, verify_exhibit_files(manifest, root))

  render_result <- NULL
  if (!length(errors) && isTRUE(render)) {
    quarto <- Sys.which("quarto")
    if (!nzchar(quarto)) {
      errors <- c(errors, "Quarto is not installed")
    } else {
      render_dir <- ensure_dir(fs::path(tempdir(), paste0("paperrep-render-", Sys.getpid())))
      cache_dir <- ensure_dir(fs::path(render_dir, "cache"))
      render_result <- processx::run(
        quarto,
        c("render", qmd, "--output-dir", render_dir),
        wd = root,
        env = c(
          DENO_DIR = cache_dir,
          XDG_CACHE_HOME = cache_dir,
          PATH = Sys.getenv("PATH")
        ),
        error_on_status = FALSE
      )
      if (render_result$status != 0L) errors <- c(errors, paste("Quarto render failed:", render_result$stderr))
    }
  }
  report <- list(
    verified_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
    passed = !length(errors),
    errors = errors,
    rendered = !is.null(render_result) && render_result$status == 0L
  )
  write_utf8(jsonlite::toJSON(report, pretty = TRUE, auto_unbox = TRUE), fs::path(root, "verification.json"))
  report
}
