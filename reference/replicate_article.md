# Run a chat-level automatic paper replication with Codex

Run a chat-level automatic paper replication with Codex

## Usage

``` r
replicate_article(
  paper,
  author_package,
  output,
  supplement = NULL,
  mode = "mostly-automatic",
  max_repair_rounds = 3L,
  allow_codex_data = NULL
)
```

## Arguments

- paper:

  Original paper PDF.

- author_package:

  Author replication directory or archive.

- output:

  New or empty project directory.

- supplement:

  Optional supplement PDF.

- mode:

  Currently \`"mostly-automatic"\`.

- max_repair_rounds:

  Maximum automatic repair attempts.

- allow_codex_data:

  Explicit consent for Codex to read all project data.
