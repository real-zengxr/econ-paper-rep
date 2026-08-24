automatic_agent_instructions <- function() paste(
  "# paperrep automatic replication agent",
  "",
  "You are working inside one economics-paper replication project.",
  "Read the local paper, supplement, extracted evidence, author scripts, and data.",
  "Never execute author scripts blindly: inspect them, then reimplement the analysis in readable R.",
  "Preserve inputs exactly and never publish or copy them outside this project.",
  "Use tidyverse-style transformations and common economics packages. Use modelsummary for regression tables, gt for non-regression tables, and ggplot2 for figures.",
  "Organize replication.qmd along the research argument. Interleave wrangling, models, tables, figures, and substantive explanations; visibly distinguish their roles without splitting them into disconnected parts.",
  "Before code, explain the entire research process and map each task to its package/helper.",
  "For every design, structurally state model, estimand, treatment, comparison, sample, covariates, fixed effects, weights, standard errors/clustering, and identifying assumption.",
  "Put original paper tables/figures in evidence/paper/exhibits in useful PNG/CSV formats and link them near replicated outcomes.",
  "Explain the aim and substantive meaning of every exhibit. Put detailed original-versus-replication differences only in the final audit appendix.",
  "Do not fabricate results. Record uncertain, high-impact judgments as pending review items.",
  "Render and inspect the Quarto output when tools are available.", sep = "\n"
)

stage_prompt <- function(stage, extra = NULL) {
  common <- paste(
    "Continue the same paper replication. Follow AGENTS.md and edit project files directly.",
    "Return the required structured stage result. Confidence below 0.90 for high-impact design choices or below 0.80 for routine choices must produce status needs_human and concrete review_items.",
    "Do not claim completion unless every extracted exhibit is accounted for.")
  task <- switch(stage,
    design = paste(
      "Analyze the paper, supplement, author-package inventory, data metadata, and author code.",
      "Upgrade replication.yml from placeholders into an evidence-backed research map.",
      "Identify the question, data provenance, treatment, estimand, sample, models, inference, and every table/figure mapping.",
      "Do not run the author scripts. Mark unresolved judgments for human review."),
    implement = paste(
      "Implement the full readable R/Quarto replication now.",
      "Create or revise replication.qmd and R/helpers.R, reproduce all feasible outcomes, use modelsummary for regression tables with significance stars, improve other tables, and add sufficient exhibit explanations.",
      "Keep detailed comparison results in the appendix and original exhibit artifacts in the evidence folder."),
    verify = paste(
      "Run the complete replication and render it. Compare every replicated exhibit with its extracted original benchmark.",
      "Repair code or presentation errors that do not require changing the scientific design.",
      "Write verification.json and leave an auditable explanation for every mismatch."),
    repair = paste(
      "The deterministic verification did not pass. Inspect verification.json and render logs, repair the project, rerun it, and update comparisons.",
      "Do not silently change the treatment, sample, model, inference, or benchmark to force a match."),
    chat = "Apply the user's follow-up instruction while preserving the audit trail.",
    abort_paperrep("Unknown pipeline stage: {stage}")
  )
  paste(common, task, extra %||% "", sep = "\n\n")
}

confirm_data_access <- function(allow_codex_data) {
  disclosure <- paste(
    "Codex will be allowed to read the paper, supplement, author package, and generated project files.",
    "These materials are sent to OpenAI under your signed-in ChatGPT/Codex account and its applicable data controls.",
    "Do not proceed with confidential or restricted material unless you are authorized to share it.")
  if (isTRUE(allow_codex_data)) return(list(allowed = TRUE, disclosure = disclosure, consented_at = utc_now()))
  if (identical(allow_codex_data, FALSE)) abort_paperrep("Codex data access was declined.", class = "paperrep_consent_error")
  if (!interactive()) abort_paperrep("Non-interactive use requires allow_codex_data = TRUE after reviewing the data-access disclosure.", class = "paperrep_consent_error")
  answer <- readline(paste0(disclosure, "\nAllow this access? [y/N] "))
  if (!tolower(trimws(answer)) %in% c("y", "yes")) abort_paperrep("Codex data access was declined.", class = "paperrep_consent_error")
  list(allowed = TRUE, disclosure = disclosure, consented_at = utc_now())
}

initialize_local_repo <- function(project) {
  git <- Sys.which("git")
  if (!nzchar(git) || fs::dir_exists(fs::path(project, ".git"))) return(invisible(FALSE))
  result <- processx::run(git, c("init", "--quiet", project), error_on_status = FALSE)
  if (result$status != 0L) abort_paperrep("Could not initialize the local Git workspace required by Codex.")
  write_utf8(c("inputs/", "derived/", "output/", ".paperrep/logs/", "*.html", "*.pdf"), fs::path(project, ".gitignore"))
  invisible(TRUE)
}

reconcile_pipeline <- function(project, render = TRUE) {
  report <- tryCatch(verify_project(fs::path(project, "replication.yml"), render = render),
                     error = function(e) list(passed = FALSE, errors = conditionMessage(e), rendered = FALSE))
  if (isTRUE(report$passed)) {
    set_state(project, status = "complete", current_stage = "complete", last_error = NULL)
  } else {
    set_state(project, status = "incomplete", last_error = paste(report$errors, collapse = "\n"))
  }
  report
}

continue_pipeline <- function(project) {
  state <- read_state(project)
  stages <- c("design", "implement", "verify")
  completed <- names(Filter(function(x) identical(x$status, "completed"), state$stages %||% list()))
  stages <- setdiff(stages, completed)
  for (stage in stages) {
    result <- run_codex_stage(project, stage_prompt(stage), stage)
    high_impact <- any(vapply(result$review_items %||% list(), function(x) isTRUE(x$high_impact), logical(1)))
    below_gate <- result$confidence < if (high_impact) 0.9 else 0.8
    if (identical(result$status, "needs_human") || high_impact || below_gate) {
      set_state(project, status = "needs_human", current_stage = stage)
      return(invisible(replication_status(project)))
    }
  }
  report <- reconcile_pipeline(project)
  if (isTRUE(report$passed)) return(invisible(replication_status(project)))
  state <- read_state(project)
  while (state$repair_round < state$max_repair_rounds) {
    round <- state$repair_round + 1L
    set_state(project, status = "repairing", current_stage = "repair", repair_round = round)
    result <- run_codex_stage(project, stage_prompt("repair", paste("Repair round", round)), paste0("repair-", round))
    if (identical(result$status, "needs_human")) return(invisible(set_state(project, status = "needs_human")))
    report <- reconcile_pipeline(project)
    if (isTRUE(report$passed)) return(invisible(replication_status(project)))
    state <- read_state(project)
  }
  set_state(project, status = "incomplete", current_stage = "audit")
  abort_paperrep("Replication remains incomplete after {state$max_repair_rounds} repair rounds. Review verification.json and .paperrep logs.", class = "paperrep_incomplete")
}

#' Run a chat-level automatic paper replication with Codex
#' @param paper Original paper PDF.
#' @param author_package Author replication directory or archive.
#' @param output New or empty project directory.
#' @param supplement Optional supplement PDF.
#' @param mode Currently `"mostly-automatic"`.
#' @param max_repair_rounds Maximum automatic repair attempts.
#' @param allow_codex_data Explicit consent for Codex to read all project data.
#' @export
replicate_article <- function(paper, author_package, output, supplement = NULL,
                              mode = "mostly-automatic", max_repair_rounds = 3L,
                              allow_codex_data = NULL) {
  if (!identical(mode, "mostly-automatic")) abort_paperrep("mode must be 'mostly-automatic'.")
  if (length(max_repair_rounds) != 1L || max_repair_rounds < 0) abort_paperrep("max_repair_rounds must be a non-negative number.")
  consent <- confirm_data_access(allow_codex_data)
  codex_preflight()
  init_replication(paper, author_package, output, supplement = supplement)
  project <- fs::path_abs(output)
  initialize_local_repo(project)
  ensure_dir(fs::path(paperrep_dir(project), "logs"))
  write_utf8(automatic_agent_instructions(), fs::path(project, "AGENTS.md"))
  new_state(project, max_repair_rounds, consent)
  manifest <- read_manifest(fs::path(project, "replication.yml"))
  manifest$agent$mode <- mode
  manifest$privacy$codex_full_project_access <- TRUE
  manifest$privacy$consented_at <- consent$consented_at
  write_manifest(manifest, fs::path(project, "replication.yml"))
  continue_pipeline(project)
}

#' Resume an interrupted replication
#' @param project Replication project directory.
#' @param instruction Optional natural-language instruction for Codex.
#' @export
resume_replication <- function(project, instruction = NULL) {
  project <- fs::path_abs(project)
  codex_preflight()
  state <- read_state(project)
  if (!is.null(instruction)) {
    run_codex_stage(project, stage_prompt("chat", instruction), paste0("followup-", format(Sys.time(), "%Y%m%d%H%M%S")))
    reconcile_pipeline(project)
    return(invisible(replication_status(project)))
  }
  continue_pipeline(project)
}

#' Open the persistent replication conversation in Codex
#' @param project Replication project directory.
#' @param instruction Optional opening instruction.
#' @export
replication_chat <- function(project, instruction = NULL) {
  if (!interactive()) abort_paperrep("replication_chat() needs an interactive terminal. Use resume_replication(project, instruction) in scripts.")
  project <- fs::path_abs(project)
  codex_preflight()
  state <- read_state(project)
  if (is.null(state$thread_id)) abort_paperrep("No Codex conversation exists for this project yet.")
  args <- c("resume", "--include-non-interactive", state$thread_id, "-C", project,
            "-s", "workspace-write", "--approve-for-me", "--no-alt-screen")
  if (!is.null(instruction)) args <- c(args, instruction)
  status <- system2(codex_binary(), args)
  reconcile_pipeline(project, render = FALSE)
  invisible(status)
}

#' Confirm human-review decisions
#' @param project Replication project directory.
#' @param review_ids Review IDs to confirm.
#' @param note Optional reviewer note.
#' @export
approve_review <- function(project, review_ids, note = NULL) {
  path <- fs::path(fs::path_abs(project), "replication.yml")
  manifest <- read_manifest(path)
  known <- vapply(manifest$review_items %||% list(), function(x) x$id %||% "", character(1))
  unknown <- setdiff(review_ids, known)
  if (length(unknown)) abort_paperrep("Unknown review IDs: {paste(unknown, collapse = ', ')}")
  for (i in seq_along(manifest$review_items)) if (manifest$review_items[[i]]$id %in% review_ids) {
    manifest$review_items[[i]]$status <- "confirmed"
    if (!is.null(note)) manifest$review_items[[i]]$reviewer_note <- note
  }
  write_manifest(manifest, path)
  set_state(project, status = "initialized", current_stage = "review-approved")
  invisible(manifest)
}
