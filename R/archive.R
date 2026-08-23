archive_entries <- function(package) {
  if (fs::dir_exists(package)) return(character())
  lower <- tolower(package)
  if (grepl("[.]zip$", lower)) {
    return(utils::unzip(package, list = TRUE)$Name)
  }
  if (grepl("[.](tar|tar[.]gz|tgz)$", lower)) {
    return(utils::untar(package, list = TRUE))
  }
  abort_paperrep("Unsupported package type. Use a directory, .zip, .tar, .tar.gz, or .tgz.")
}

validate_archive_entries <- function(entries) {
  normalized <- gsub("\\\\", "/", entries)
  unsafe <- grepl("^/", normalized) |
    grepl("^[A-Za-z]:/", normalized) |
    vapply(strsplit(normalized, "/", fixed = TRUE), function(x) any(x == ".."), logical(1))
  if (any(unsafe)) {
    abort_paperrep(c(
      "Archive contains unsafe paths and was not extracted.",
      "x" = paste(entries[unsafe], collapse = ", ")
    ), "paperrep_unsafe_archive")
  }
  invisible(entries)
}

copy_package <- function(package, destination) {
  destination <- ensure_dir(destination)
  if (fs::dir_exists(package)) {
    links <- fs::dir_ls(package, recurse = TRUE, type = "symlink", all = TRUE, fail = FALSE)
    if (length(links)) abort_paperrep("Author-package directories may not contain symbolic links.")
    files <- fs::dir_ls(package, recurse = TRUE, type = "file", all = TRUE)
    for (file in files) {
      target <- fs::path(destination, fs::path_rel(file, package))
      ensure_dir(fs::path_dir(target))
      fs::file_copy(file, target, overwrite = FALSE)
    }
    return(destination)
  }

  entries <- archive_entries(package)
  validate_archive_entries(entries)
  if (grepl("[.]zip$", tolower(package))) {
    utils::unzip(package, exdir = destination)
  } else {
    utils::untar(package, exdir = destination)
  }
  links <- fs::dir_ls(destination, recurse = TRUE, type = "symlink", all = TRUE, fail = FALSE)
  if (length(links)) abort_paperrep("Extracted archives may not contain symbolic links.")
  destination
}

file_kind <- function(extension) {
  switch(tolower(extension),
    r = "R code", rmd = "R Markdown", qmd = "Quarto",
    do = "Stata code", ado = "Stata code", py = "Python code",
    csv = "tabular data", tsv = "tabular data", txt = "text",
    xls = "Excel data", xlsx = "Excel data", dta = "Stata data",
    sav = "SPSS data", sas7bdat = "SAS data", rds = "R data",
    rda = "R data", rdata = "R data", parquet = "Parquet data",
    pdf = "PDF", "other"
  )
}

inspect_dataset <- function(path, kind, max_rows = 1000L) {
  result <- list(rows = NA_integer_, columns = NA_integer_, names = character(), error = NULL)
  reader <- tryCatch({
    ext <- tolower(fs::path_ext(path))
    data <- switch(ext,
      csv = utils::read.csv(path, nrows = max_rows, check.names = FALSE),
      tsv = utils::read.delim(path, nrows = max_rows, check.names = FALSE),
      dta = if (is_installed("haven")) haven::read_dta(path, n_max = max_rows) else NULL,
      sav = if (is_installed("haven")) haven::read_sav(path, n_max = max_rows) else NULL,
      xls = if (is_installed("readxl")) readxl::read_excel(path, n_max = max_rows) else NULL,
      xlsx = if (is_installed("readxl")) readxl::read_excel(path, n_max = max_rows) else NULL,
      parquet = if (is_installed("arrow")) arrow::read_parquet(path, as_data_frame = TRUE) else NULL,
      rds = readRDS(path),
      NULL
    )
    data
  }, error = function(e) e)

  if (inherits(reader, "error")) {
    result$error <- conditionMessage(reader)
  } else if (is.data.frame(reader)) {
    result$rows <- nrow(reader)
    result$columns <- ncol(reader)
    result$names <- names(reader)
  }
  result
}

#' Inventory an extracted author package
#' @param package_dir Directory containing safely extracted author files.
#' @param output Optional path for the JSON inventory.
#' @export
inventory_package <- function(package_dir, output = NULL) {
  package_dir <- fs::path_abs(package_dir)
  files <- fs::dir_ls(package_dir, recurse = TRUE, type = "file", all = TRUE)
  inventory <- lapply(files, function(path) {
    kind <- file_kind(fs::path_ext(path))
    info <- fs::file_info(path)
    item <- list(
      path = relative_path(path, package_dir),
      extension = tolower(fs::path_ext(path)),
      kind = kind,
      bytes = unname(info$size),
      sha256 = digest::digest(file = path, algo = "sha256", serialize = FALSE)
    )
    if (grepl("data$", kind)) item$dataset <- inspect_dataset(path, kind)
    item
  })
  names(inventory) <- NULL
  if (!is.null(output)) {
    write_utf8(jsonlite::toJSON(inventory, pretty = TRUE, auto_unbox = TRUE, na = "null"), output)
  }
  inventory
}
