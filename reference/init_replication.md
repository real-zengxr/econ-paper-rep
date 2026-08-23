# Initialize a guided replication project

Initialize a guided replication project

## Usage

``` r
init_replication(
  paper,
  package,
  output,
  llm_provider = "none",
  llm_model = NULL
)
```

## Arguments

- paper:

  Path to the original paper PDF.

- package:

  Author-package directory or supported archive.

- output:

  New or empty destination directory.

- llm_provider:

  Either \`"none"\` or \`"openai"\`.

- llm_model:

  Explicit model ID when OpenAI assistance is enabled.
