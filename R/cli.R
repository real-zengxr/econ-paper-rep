cli_usage <- function() {
  paste(
    "Usage:",
    "  Rscript replicate.R init --paper PAPER.pdf --package PACKAGE --output DIR [--llm-provider none|openai] [--llm-model MODEL]",
    "  Rscript replicate.R generate --config DIR/replication.yml",
    "  Rscript replicate.R verify --config DIR/replication.yml [--no-render]",
    sep = "\n"
  )
}

parse_cli_options <- function(args) {
  values <- list()
  flags <- character()
  i <- 1L
  while (i <= length(args)) {
    token <- args[[i]]
    if (!startsWith(token, "--")) abort_paperrep("Unexpected argument: {token}")
    name <- sub("^--", "", token)
    if (name == "no-render") {
      flags <- c(flags, name)
      i <- i + 1L
    } else {
      if (i == length(args)) abort_paperrep("Missing value for {token}")
      values[[gsub("-", "_", name, fixed = TRUE)]] <- args[[i + 1L]]
      i <- i + 2L
    }
  }
  values$flags <- flags
  values
}

required_option <- function(options, name) {
  value <- options[[name]]
  if (is.null(value)) abort_paperrep("Missing required option --{gsub('_', '-', name, fixed = TRUE)}")
  value
}

paperrep_cli <- function(args) {
  if (!length(args) || args[[1]] %in% c("-h", "--help", "help")) {
    cat(cli_usage(), "\n")
    return(0L)
  }
  command <- args[[1]]
  options <- tryCatch(parse_cli_options(args[-1]), error = function(e) e)
  if (inherits(options, "error")) {
    cli::cli_alert_danger(conditionMessage(options))
    return(2L)
  }
  result <- tryCatch({
    if (command == "init") {
      init_replication(
        required_option(options, "paper"), required_option(options, "package"),
        required_option(options, "output"), options$llm_provider %||% "none", options$llm_model
      )
      cli::cli_alert_success("Initialized replication project at {.path {options$output}}")
    } else if (command == "generate") {
      qmd <- generate_project(required_option(options, "config"))
      cli::cli_alert_success("Generated {.path {qmd}}")
    } else if (command == "verify") {
      report <- verify_project(required_option(options, "config"), render = !"no-render" %in% options$flags)
      if (!report$passed) {
        cli::cli_alert_danger(paste(report$errors, collapse = "\n"))
        return(1L)
      }
      cli::cli_alert_success("Verification passed")
    } else {
      cli::cli_alert_danger("Unknown command: {command}")
      cat(cli_usage(), "\n")
      return(2L)
    }
    0L
  }, error = function(e) {
    cli::cli_alert_danger(conditionMessage(e))
    1L
  })
  result
}

