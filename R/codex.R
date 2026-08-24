parse_codex_login <- function(text) {
  text <- paste(text, collapse = "\n")
  if (grepl("logged in using chatgpt", text, ignore.case = TRUE)) return("chatgpt")
  if (grepl("api key|openai_api_key", text, ignore.case = TRUE)) return("api")
  "none"
}

codex_binary <- function() {
  binary <- Sys.which("codex")
  if (!nzchar(binary)) abort_paperrep("Codex CLI is not installed or is not on PATH.")
  unname(binary)
}

codex_preflight <- function() {
  binary <- codex_binary()
  login <- processx::run(binary, c("login", "status"), error_on_status = FALSE)
  auth <- parse_codex_login(c(login$stdout, login$stderr))
  if (!identical(auth, "chatgpt")) {
    abort_paperrep("Codex must be signed in with ChatGPT. Run `codex login`; API-key authentication is intentionally not supported.")
  }
  help <- processx::run(binary, c("exec", "--help"), error_on_status = FALSE)$stdout
  required <- c("--json", "--output-schema", "resume")
  missing <- required[!vapply(required, grepl, logical(1), x = help, fixed = TRUE)]
  if (length(missing)) abort_paperrep("Your Codex CLI is missing required capabilities: {paste(missing, collapse = ', ')}")
  invisible(list(binary = binary, auth = auth))
}

codex_command <- function(project, prompt, stage, thread_id = NULL) {
  schema <- stage_schema(project)
  result_path <- fs::path(paperrep_dir(project), paste0(stage, "-result.json"))
  if (is.null(thread_id)) {
    c("exec", "-C", fs::path_abs(project), "--sandbox", "workspace-write",
      "--approve-for-me", "--json", "--output-schema", schema,
      "-o", result_path, prompt)
  } else {
    c("exec", "resume", thread_id, "--json", "--output-schema", schema,
      "-o", result_path, prompt)
  }
}

stage_schema <- function(project) {
  path <- fs::path(paperrep_dir(project), "stage-result.schema.json")
  schema <- list(
    type = "object", additionalProperties = FALSE,
    required = c("status", "summary", "confidence", "review_items", "artifacts"),
    properties = list(
      status = list(type = "string", enum = c("completed", "needs_human", "failed")),
      summary = list(type = "string"), confidence = list(type = "number", minimum = 0, maximum = 1),
      review_items = list(type = "array", items = list(
        type = "object", additionalProperties = FALSE,
        required = c("id", "label", "reason", "high_impact", "evidence", "proposed_value"),
        properties = list(
          id = list(type = "string"), label = list(type = "string"), reason = list(type = "string"),
          high_impact = list(type = "boolean"), evidence = list(type = "string"), proposed_value = list(type = "string")
        )
      )),
      artifacts = list(type = "array", items = list(type = "string"))
    )
  )
  write_utf8(jsonlite::toJSON(schema, pretty = TRUE, auto_unbox = TRUE), path)
  path
}

extract_thread_id <- function(lines) {
  for (line in lines[nzchar(lines)]) {
    event <- tryCatch(jsonlite::fromJSON(line), error = function(e) NULL)
    if (!is.null(event$thread_id)) return(event$thread_id)
  }
  NULL
}

default_codex_runner <- function(project, prompt, stage, thread_id = NULL) {
  binary <- codex_binary()
  result_path <- fs::path(paperrep_dir(project), paste0(stage, "-result.json"))
  args <- codex_command(project, prompt, stage, thread_id)
  run <- processx::run(binary, args, wd = project, error_on_status = FALSE, timeout = Inf)
  log_path <- fs::path(paperrep_dir(project), "logs", paste0(stage, "-", format(Sys.time(), "%Y%m%d-%H%M%S"), ".jsonl"))
  write_utf8(run$stdout, log_path)
  parsed <- if (fs::file_exists(result_path)) jsonlite::fromJSON(result_path, simplifyVector = FALSE) else NULL
  list(status = run$status, result = parsed, thread_id = extract_thread_id(strsplit(run$stdout, "\n", fixed = TRUE)[[1]]), stderr = run$stderr)
}

run_codex_stage <- function(project, prompt, stage) {
  state <- read_state(project)
  runner <- getOption("paperrep.codex_runner", default_codex_runner)
  outcome <- runner(project, prompt, stage, state$thread_id)
  thread <- outcome$thread_id %||% state$thread_id
  if (is.null(outcome$result) || outcome$status != 0L) {
    set_state(project, status = "failed", current_stage = stage,
              thread_id = thread, last_error = outcome$stderr %||% "Codex did not return a stage result")
    abort_paperrep("Codex stage '{stage}' failed. See .paperrep/logs.", class = "paperrep_codex_error")
  }
  result <- outcome$result
  manifest_path <- fs::path(project, "replication.yml")
  if (fs::file_exists(manifest_path)) {
    manifest <- read_manifest(manifest_path)
    manifest$agent$session_id <- thread
    for (candidate in result$review_items %||% list()) {
      ids <- vapply(manifest$review_items %||% list(), function(x) x$id %||% "", character(1))
      position <- match(candidate$id, ids)
      item <- c(candidate, list(status = "pending", reviewer_note = ""))
      if (is.na(position)) manifest$review_items[[length(manifest$review_items) + 1L]] <- item else {
        existing_status <- manifest$review_items[[position]]$status %||% "pending"
        existing_note <- manifest$review_items[[position]]$reviewer_note %||% ""
        manifest$review_items[[position]] <- c(candidate, list(status = existing_status, reviewer_note = existing_note))
      }
    }
    write_manifest(manifest, manifest_path)
  }
  set_state(project, status = result$status, current_stage = stage, thread_id = thread,
            .stage = list(name = stage, value = c(result, list(completed_at = utc_now()))))
  result
}
