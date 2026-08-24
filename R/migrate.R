#' Upgrade an older replication manifest
#' @param config Path to `replication.yml`.
#' @export
upgrade_manifest <- function(config) {
  config <- require_file(config, "Manifest")
  manifest <- read_manifest(config)
  schema <- manifest$schema_version %||% 1L
  if (schema >= 3L) return(invisible(config))
  backup <- paste0(config, ".schema", schema, ".bak")
  fs::file_copy(config, backup, overwrite = FALSE)
  manifest$schema_version <- 3L
  manifest$agent <- list(provider = "codex_cli", auth = "chatgpt", mode = "manual", session_id = NULL)
  manifest$privacy <- list(codex_full_project_access = FALSE, consented_at = NULL)
  manifest$pipeline <- list(status = "initialized", current_stage = "intake")
  manifest$llm <- NULL
  write_manifest(manifest, config)
  invisible(config)
}
