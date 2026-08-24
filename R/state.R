paperrep_dir <- function(project) fs::path(fs::path_abs(project), ".paperrep")

state_path <- function(project) fs::path(paperrep_dir(project), "state.json")

utc_now <- function() format(Sys.time(), tz = "UTC", usetz = TRUE)

write_state <- function(state, project) {
  path <- state_path(project)
  ensure_dir(fs::path_dir(path))
  temporary <- paste0(path, ".tmp")
  write_utf8(jsonlite::toJSON(state, pretty = TRUE, auto_unbox = TRUE, null = "null"), temporary)
  fs::file_move(temporary, path)
  invisible(state)
}

read_state <- function(project) {
  path <- require_file(state_path(project), "Replication state")
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

new_state <- function(project, max_repair_rounds, consent) {
  now <- utc_now()
  state <- list(
    schema_version = 1L, project = fs::path_abs(project), status = "initialized",
    current_stage = "intake", thread_id = NULL, repair_round = 0L,
    max_repair_rounds = as.integer(max_repair_rounds), consent = consent,
    stages = list(), last_error = NULL, created_at = now, updated_at = now
  )
  write_state(state, project)
}

set_state <- function(project, ..., .stage = NULL) {
  state <- read_state(project)
  changes <- list(...)
  for (name in names(changes)) state[[name]] <- changes[[name]]
  if (!is.null(.stage)) {
    state$stages[[.stage$name]] <- .stage$value
  }
  state$updated_at <- utc_now()
  write_state(state, project)
}

#' Inspect the automatic replication state
#' @param project Replication project directory.
#' @export
replication_status <- function(project) read_state(project)
