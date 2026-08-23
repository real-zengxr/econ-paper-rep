displayed_digits <- function(value) {
  text <- as.character(value)
  if (!grepl("[.]", text, fixed = FALSE)) return(0L)
  nchar(sub("^[^.]*[.]", "", text))
}

#' Compare a replicated value with a published value
#' @param paper Published value, preferably retaining its displayed precision.
#' @param replicated Numeric value produced by the replication.
#' @param digits Optional number of displayed decimal places.
#' @param exact Whether equality must be exact, as for sample sizes.
#' @export
compare_values <- function(paper, replicated, digits = NULL, exact = FALSE) {
  paper_number <- suppressWarnings(as.numeric(paper))
  replicated_number <- suppressWarnings(as.numeric(replicated))
  if (is.na(paper_number) || is.na(replicated_number)) {
    return(data.frame(paper, replicated, absolute_difference = NA_real_, relative_difference = NA_real_, status = "unverified"))
  }
  digits <- digits %||% displayed_digits(paper)
  absolute <- replicated_number - paper_number
  relative <- if (paper_number == 0) NA_real_ else absolute / abs(paper_number)
  matches <- if (exact) identical(paper_number, replicated_number) else round(replicated_number, digits) == round(paper_number, digits)
  data.frame(
    paper = paper_number,
    replicated = replicated_number,
    absolute_difference = absolute,
    relative_difference = relative,
    status = if (matches) "match" else "mismatch"
  )
}

#' Compare a tidy table of replicated and published values
#' @param benchmark Data frame containing matching keys and a numeric `value`.
#' @param replication Data frame containing the same keys and a numeric `value`.
#' @param key Character vector naming the matching columns.
#' @param digits Number of published decimal places.
#' @param exact Optional row labels requiring exact comparison. Reserved for
#'   project-specific comparison extensions.
#' @export
compare_table <- function(benchmark, replication, key, digits = 3L, exact = character()) {
  missing_columns <- setdiff(c(key, "value"), names(benchmark))
  if (length(missing_columns)) abort_paperrep("Benchmark is missing columns: {paste(missing_columns, collapse = ', ')}")
  missing_columns <- setdiff(c(key, "value"), names(replication))
  if (length(missing_columns)) abort_paperrep("Replication is missing columns: {paste(missing_columns, collapse = ', ')}")
  joined <- merge(benchmark, replication, by = key, all = TRUE, suffixes = c("_paper", "_replicated"))
  joined$absolute_difference <- joined$value_replicated - joined$value_paper
  joined$relative_difference <- joined$absolute_difference / abs(joined$value_paper)
  exact_row <- rep(FALSE, nrow(joined))
  if (length(exact) && length(key)) exact_row <- joined[[key[[1]]]] %in% exact
  matched <- ifelse(
    exact_row,
    joined$value_paper == joined$value_replicated,
    round(joined$value_paper, digits) == round(joined$value_replicated, digits)
  )
  joined$status <- ifelse(
    is.na(joined$value_paper) | is.na(joined$value_replicated), "unverified",
    ifelse(matched, "match", "mismatch")
  )
  joined
}
