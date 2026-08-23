#' Initialize a guided replication project
#' @param paper Path to the original paper PDF.
#' @param package Author-package directory or supported archive.
#' @param output New or empty destination directory.
#' @param llm_provider Either `"none"` or `"openai"`.
#' @param llm_model Explicit model ID when OpenAI assistance is enabled.
#' @export
init_replication <- function(paper, package, output, llm_provider = "none", llm_model = NULL) {
  paper <- require_file(paper, "Paper PDF")
  if (!fs::dir_exists(package) && !fs::file_exists(package)) abort_paperrep("Author package does not exist: {.path {package}}")
  if (!llm_provider %in% c("none", "openai")) abort_paperrep("llm_provider must be 'none' or 'openai'.")
  output <- fs::path_abs(output)
  if (fs::dir_exists(output) && length(fs::dir_ls(output, all = TRUE))) {
    abort_paperrep("Output directory must be new or empty: {.path {output}}")
  }
  ensure_dir(output)
  inputs <- ensure_dir(fs::path(output, "inputs"))
  evidence <- ensure_dir(fs::path(output, "evidence"))

  fs::file_copy(paper, fs::path(inputs, "paper.pdf"), overwrite = FALSE)
  package_dir <- copy_package(package, fs::path(inputs, "author-package"))
  paper_meta <- extract_paper(fs::path(inputs, "paper.pdf"), fs::path(evidence, "paper"))
  inventory <- inventory_package(package_dir, fs::path(evidence, "author-package.json"))
  manifest <- manifest_template(output, paper_meta, inventory, llm_provider, llm_model)

  if (identical(llm_provider, "openai")) {
    evidence_text <- readLines(fs::path(evidence, "paper", "paper-text.txt"), warn = FALSE)
    code_files <- utils::head(Filter(function(x) grepl("code$|Quarto|R Markdown", x$kind), inventory), 20L)
    code_evidence <- vapply(code_files, function(item) {
      path <- fs::path(package_dir, item$path)
      lines <- readLines(path, warn = FALSE, encoding = "UTF-8", n = 400L)
      paste0("FILE: ", item$path, "\n", paste(lines, collapse = "\n"))
    }, character(1))
    prompt <- paste(
      "PAPER:\n", paste(utils::head(evidence_text, 800L), collapse = "\n"),
      "\n\nAUTHOR FILE INVENTORY:\n",
      jsonlite::toJSON(code_files, auto_unbox = TRUE, pretty = TRUE),
      "\n\nAUTHOR CODE EXCERPTS:\n", paste(code_evidence, collapse = "\n\n"),
      "\n\nEXTRACTED EXHIBITS:\n", jsonlite::toJSON(paper_meta$exhibits, auto_unbox = TRUE, pretty = TRUE)
    )
    proposal <- request_openai_interpretation(prompt, llm_model)
    manifest$paper$question <- proposal$question
    manifest$paper$empirical_design$treatment <- proposal$treatment
    manifest$paper$empirical_design$comparison_group <- proposal$comparison_group
    manifest$paper$empirical_design$estimand <- proposal$estimand
    manifest$paper$empirical_design$model <- proposal$model
    manifest$paper$empirical_design$inference <- proposal$inference
    manifest$analysis$sections[[1]]$wrangling_code <- proposal$wrangling_code
    manifest$analysis$sections[[1]]$model_code <- proposal$model_code
    for (mapping in proposal$exhibit_mappings) {
      index <- match(mapping$id, vapply(manifest$exhibits, `[[`, character(1), "id"))
      if (!is.na(index)) manifest$exhibits[[index]]$result_object <- mapping$result_object
    }
    write_utf8(jsonlite::toJSON(proposal, pretty = TRUE, auto_unbox = TRUE), fs::path(evidence, "llm-proposal.json"))
  }
  write_manifest(manifest, fs::path(output, "replication.yml"))
  invisible(output)
}
