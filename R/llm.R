interpretation_schema <- function() {
  list(
    type = "object",
    additionalProperties = FALSE,
    properties = list(
      question = list(type = "string"),
      treatment = list(type = "string"),
      comparison_group = list(type = "string"),
      estimand = list(type = "string"),
      model = list(type = "string"),
      inference = list(type = "string"),
      evidence = list(type = "array", items = list(type = "string")),
      wrangling_code = list(type = "array", items = list(type = "string")),
      model_code = list(type = "array", items = list(type = "string")),
      exhibit_mappings = list(
        type = "array",
        items = list(
          type = "object",
          additionalProperties = FALSE,
          properties = list(
            id = list(type = "string"),
            result_object = list(type = "string")
          ),
          required = c("id", "result_object")
        )
      )
    ),
    required = c(
      "question", "treatment", "comparison_group", "estimand", "model",
      "inference", "evidence", "wrangling_code", "model_code", "exhibit_mappings"
    )
  )
}

openai_payload <- function(input, model) {
  list(
    model = model,
    store = FALSE,
    instructions = paste(
      "Extract empirical-design claims only from the supplied evidence.",
      "Do not invent missing details. Write 'TBD' when evidence is insufficient."
    ),
    input = input,
    text = list(format = list(
      type = "json_schema",
      name = "paper_replication_interpretation",
      strict = TRUE,
      schema = interpretation_schema()
    ))
  )
}

response_output_text <- function(response) {
  pieces <- unlist(lapply(response$output %||% list(), function(item) {
    vapply(Filter(function(x) identical(x$type, "output_text"), item$content %||% list()), function(x) x$text, character(1))
  }), use.names = FALSE)
  if (!length(pieces)) abort_paperrep("OpenAI response did not contain output_text.")
  paste(pieces, collapse = "")
}

request_openai_interpretation <- function(input, model, api_key = Sys.getenv("OPENAI_API_KEY")) {
  if (!nzchar(api_key)) abort_paperrep("OPENAI_API_KEY is required when --llm-provider=openai.")
  if (is.null(model) || !nzchar(model)) abort_paperrep("--llm-model is required when --llm-provider=openai.")
  if (!nzchar(Sys.which("curl"))) abort_paperrep("curl is required when --llm-provider=openai.")
  request_file <- tempfile(fileext = ".json")
  response_file <- tempfile(fileext = ".json")
  auth_file <- tempfile(fileext = ".curl-config")
  on.exit(unlink(c(request_file, response_file, auth_file)), add = TRUE)
  writeLines(jsonlite::toJSON(openai_payload(input, model), auto_unbox = TRUE, null = "null"), request_file)
  escaped_key <- gsub("([\\\\\"])", "\\\\\\1", api_key, perl = TRUE)
  writeLines(paste0("header = \"Authorization: Bearer ", escaped_key, "\""), auth_file)
  Sys.chmod(auth_file, mode = "0600")
  result <- processx::run("curl", c(
    "--silent", "--show-error", "--fail-with-body",
    "https://api.openai.com/v1/responses",
    "--config", auth_file,
    "-H", "Content-Type: application/json",
    "--data-binary", paste0("@", request_file),
    "--output", response_file
  ), error_on_status = FALSE)
  if (result$status != 0L) abort_paperrep(c("OpenAI request failed.", "i" = result$stderr))
  response <- jsonlite::fromJSON(response_file, simplifyVector = FALSE)
  jsonlite::fromJSON(response_output_text(response), simplifyVector = FALSE)
}
