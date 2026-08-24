test_that("Codex login parsing accepts ChatGPT and distinguishes API auth", {
  expect_identical(parse_codex_login("Logged in using ChatGPT"), "chatgpt")
  expect_identical(parse_codex_login("Logged in with API key"), "api")
  expect_identical(parse_codex_login("Not logged in"), "none")
})

test_that("state survives updates and keeps the persistent thread", {
  project <- withr::local_tempdir()
  new_state(project, 3L, list(allowed = TRUE, consented_at = "now"))
  set_state(project, status = "completed", thread_id = "thread-123",
            .stage = list(name = "design", value = list(status = "completed")))
  state <- replication_status(project)
  expect_identical(state$thread_id, "thread-123")
  expect_identical(state$stages$design$status, "completed")
})

test_that("noninteractive automatic use requires explicit consent", {
  expect_error(confirm_data_access(NULL), class = "paperrep_consent_error")
  expect_error(confirm_data_access(FALSE), class = "paperrep_consent_error")
  expect_true(confirm_data_access(TRUE)$allowed)
})

test_that("Codex runner uses a sandbox and resumes the saved thread", {
  project <- withr::local_tempdir()
  ensure_dir(fs::path(project, ".paperrep", "logs"))
  new_state(project, 3L, list(allowed = TRUE))
  write_manifest(list(schema_version = 3L, agent = list(), paper = list(), analysis = list(),
                      exhibits = list(), review_items = list()), fs::path(project, "replication.yml"))
  calls <- list()
  mock <- function(project, prompt, stage, thread_id) {
    calls[[length(calls) + 1L]] <<- list(stage = stage, thread_id = thread_id)
    list(status = 0L, thread_id = if (is.null(thread_id)) "persistent-thread" else NULL,
         stderr = "", result = list(status = "completed", summary = "ok", confidence = .95,
                                    review_items = list(), artifacts = list()))
  }
  withr::local_options(list(paperrep.codex_runner = mock))
  run_codex_stage(project, "first", "design")
  run_codex_stage(project, "second", "implement")
  expect_null(calls[[1]]$thread_id)
  expect_identical(calls[[2]]$thread_id, "persistent-thread")
  expect_identical(read_manifest(fs::path(project, "replication.yml"))$agent$session_id, "persistent-thread")
})

test_that("stage schema makes review items explicit", {
  project <- withr::local_tempdir()
  ensure_dir(fs::path(project, ".paperrep"))
  schema <- jsonlite::fromJSON(stage_schema(project), simplifyVector = FALSE)
  expect_true("review_items" %in% schema$required)
  expect_false(schema$additionalProperties)
})

test_that("new Codex commands are sandboxed and later commands resume", {
  project <- withr::local_tempdir()
  ensure_dir(fs::path(project, ".paperrep"))
  initial <- codex_command(project, "prompt", "design")
  resumed <- codex_command(project, "prompt", "implement", "thread-1")
  expect_true(all(c("--sandbox", "workspace-write", "--approve-for-me", "--json") %in% initial))
  expect_identical(resumed[1:3], c("exec", "resume", "thread-1"))
  expect_false("--sandbox" %in% resumed)
})
