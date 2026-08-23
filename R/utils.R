`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L || identical(x, "")) y else x
}

abort_paperrep <- function(message, class = NULL) {
  cli::cli_abort(message, class = c(class, "paperrep_error"))
}

ensure_dir <- function(path) {
  fs::dir_create(path, recurse = TRUE)
  fs::path_abs(path)
}

write_utf8 <- function(text, path) {
  ensure_dir(fs::path_dir(path))
  writeLines(enc2utf8(text), path, useBytes = TRUE)
  invisible(path)
}

slugify <- function(x) {
  x <- iconv(x, to = "ASCII//TRANSLIT", sub = "")
  x <- tolower(gsub("[^A-Za-z0-9]+", "-", x))
  x <- gsub("(^-|-$)", "", x)
  ifelse(nzchar(x), x, "exhibit")
}

relative_path <- function(path, start) {
  fs::path_rel(fs::path_abs(path), start = fs::path_abs(start))
}

require_file <- function(path, label) {
  if (!fs::file_exists(path)) abort_paperrep(c("{label} does not exist: {.path {path}}"))
  fs::path_abs(path)
}

is_installed <- function(package) requireNamespace(package, quietly = TRUE)

run_checked <- function(command, args, error_message) {
  result <- processx::run(command, args, error_on_status = FALSE, echo = FALSE)
  if (result$status != 0L) {
    detail <- trimws(paste(result$stderr, result$stdout, collapse = "\n"))
    abort_paperrep(c(error_message, "i" = detail))
  }
  result
}

