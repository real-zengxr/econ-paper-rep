# Initialize a guided replication project

Initialize a guided replication project

## Usage

``` r
init_replication(
  paper,
  package,
  output,
  llm_provider = "none",
  llm_model = NULL,
  supplement = NULL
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

  Deprecated. Only \`"none"\` is accepted; use \[replicate_article()\]
  for subscription-backed Codex assistance.

- llm_model:

  Deprecated.

- supplement:

  Optional supplementary PDF.
