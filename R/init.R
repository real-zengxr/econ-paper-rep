#' Initialize a guided replication project
#' @param paper Path to the original paper PDF.
#' @param package Author-package directory or supported archive.
#' @param output New or empty destination directory.
#' @param llm_provider Deprecated. Only `"none"` is accepted; use
#'   [replicate_article()] for subscription-backed Codex assistance.
#' @param llm_model Deprecated.
#' @param supplement Optional supplementary PDF.
#' @export
init_replication <- function(paper, package, output, llm_provider = "none", llm_model = NULL,
                             supplement = NULL) {
  paper <- require_file(paper, "Paper PDF")
  if (!fs::dir_exists(package) && !fs::file_exists(package)) abort_paperrep("Author package does not exist: {.path {package}}")
  if (!identical(llm_provider, "none")) {
    abort_paperrep("API-based assistance is no longer supported. Use replicate_article(), which uses Codex CLI with ChatGPT sign-in.")
  }
  output <- fs::path_abs(output)
  if (fs::dir_exists(output) && length(fs::dir_ls(output, all = TRUE))) {
    abort_paperrep("Output directory must be new or empty: {.path {output}}")
  }
  ensure_dir(output)
  inputs <- ensure_dir(fs::path(output, "inputs"))
  evidence <- ensure_dir(fs::path(output, "evidence"))

  fs::file_copy(paper, fs::path(inputs, "paper.pdf"), overwrite = FALSE)
  if (!is.null(supplement)) {
    supplement <- require_file(supplement, "Supplement PDF")
    fs::file_copy(supplement, fs::path(inputs, "supplement.pdf"), overwrite = FALSE)
    extract_paper(fs::path(inputs, "supplement.pdf"), fs::path(evidence, "supplement"))
  }
  package_dir <- copy_package(package, fs::path(inputs, "author-package"))
  paper_meta <- extract_paper(fs::path(inputs, "paper.pdf"), fs::path(evidence, "paper"))
  inventory <- inventory_package(package_dir, fs::path(evidence, "author-package.json"))
  manifest <- manifest_template(output, paper_meta, inventory)

  write_manifest(manifest, fs::path(output, "replication.yml"))
  invisible(output)
}
