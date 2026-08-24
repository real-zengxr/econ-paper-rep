# econ-paper-rep

`paperrep` creates auditable R/Quarto replication projects from an
economics paper and its author replication package. It inventories
source files, extracts paper exhibits, records empirical decisions in a
reviewable YAML manifest, generates readable analysis code, and keeps
detailed original-versus-replicated comparisons in a final audit
appendix.

The software assists replication; it does not replace researcher
judgment. Treatment definitions, identifying assumptions, sample
restrictions, model translations, and genuine discrepancies must be
confirmed by a human.

## Installation

Install the development version from GitHub:

``` r

install.packages("pak")
pak::pak("real-zengxr/econ-paper-rep")
```

R 4.2 or newer and [Quarto](https://quarto.org/) are required. PDF
extraction works best with `pdftools`; scanned papers may additionally
need `tesseract`.

## Automatic workflow with chat-level ability

Install the [Codex CLI](https://developers.openai.com/codex/cli) and
sign in with the ChatGPT account that has your Codex subscription:

``` sh
codex login
codex login status
```

No OpenAI API key is used, and the package has no automatic API
fallback. Codex subscription limits still apply.

Keep each paper and its replication package in a local folder; you do
not need to change the working directory. The first automatic call must
explicitly allow Codex to read the paper, supplement, data, and author
code:

``` r

library(paperrep)

replicate_article(
  paper = "paper.pdf",
  author_package = "author-replication.zip",
  supplement = "supplement.pdf", # optional
  output = "work/my-paper",
  allow_codex_data = TRUE
)
```

This creates one persistent Codex conversation and carries it through
evidence extraction, research-design analysis, readable R/Quarto
implementation, rendering, comparison, and up to three repair rounds. It
pauses for uncertain treatment, sample, model, inference, or
exhibit-mapping decisions.

Inspect or continue it at any time:

``` r

replication_status("work/my-paper")

approve_review(
  "work/my-paper",
  review_ids = c("treatment", "inference"),
  note = "Confirmed against Methods section and Table 2 notes."
)
resume_replication("work/my-paper")

# A directed non-interactive follow-up in the same Codex thread
resume_replication(
  "work/my-paper",
  "Make the event-study figure colorblind-safe and explain the pre-trend test."
)

# Or reopen the same thread as a live Codex conversation
replication_chat("work/my-paper")
```

That persistent thread is the package’s chat-level ability: Codex
retains the paper-specific reasoning and prior work rather than
receiving an unrelated one-shot prompt.

## Manual workflow

For a fully manual project, initialize without Codex:

``` r

init_replication(
  paper = "paper.pdf",
  package = "author-replication.zip",
  output = "work/my-paper"
)
```

Then:

1.  Open `work/my-paper/replication.yml`.
2.  Confirm the research question, design, samples, models, inference,
    and exhibit mappings.
3.  Organize `analysis.sections` in the order of the paper’s research
    argument.
4.  Replace visible placeholder code and mark justified review items as
    `confirmed`.
5.  Generate and verify the report.

``` r

generate_project("work/my-paper/replication.yml")
verify_project("work/my-paper/replication.yml")
```

No working-directory change is required; generated code uses `here`
paths.

## Generated project

``` text
my-paper/
├── inputs/                       # immutable local copies; do not publish
├── evidence/
│   ├── paper/                    # extracted text, pages and exhibit candidates
│   └── author-package.json       # file inventory and hashes
├── R/helpers.R
├── derived/
├── replication.yml              # decisions, mappings and human-review status
├── replication.qmd              # readable source following the research argument
├── renv.lock
└── verification.json
```

Every generated report contains:

- A study overview and structured model specification
- A code-free research-process diagram and package/helper map
- Interleaved data, model, table, and figure work organized by research
  question
- A substantive result immediately after each output
- Original exhibit links
- A final appendix containing detailed replication comparisons

## Trust and privacy model

- Author files are copied as immutable inputs and never executed during
  intake.
- Archive paths are validated before extraction.
- PDF extraction and Codex interpretations are treated as candidates,
  not ground truth.
- Input papers, supplements, data, and author packages remain local by
  default.
- The repository does not contain the paper-specific materials used to
  develop the package.
- Automatic mode requires explicit one-time consent before Codex
  receives full project access.
- Authentication is delegated to `codex login`; the package never reads,
  writes, or stores Codex credentials.
- Codex runs with workspace-write sandboxing and approval handling,
  never a dangerous unrestricted sandbox.
- After three unsuccessful repairs, the project is marked incomplete and
  returns an error for human review.

## Command-line interface

Repository contributors can also use:

``` sh
Rscript replicate.R init --paper paper.pdf --package package.zip --output work/my-paper
Rscript replicate.R generate --config work/my-paper/replication.yml
Rscript replicate.R verify --config work/my-paper/replication.yml
Rscript replicate.R replicate --paper paper.pdf --package package.zip --output work/my-paper --allow-codex-data
Rscript replicate.R status --project work/my-paper
Rscript replicate.R resume --project work/my-paper --instruction "Check Table 3 clustering"
Rscript replicate.R chat --project work/my-paper
```

## Development

``` r

devtools::test()
devtools::check()
```

Issues and feature requests:
<https://github.com/real-zengxr/econ-paper-rep/issues>

## License

MIT. This license applies to the software only. Users remain responsible
for the licenses and confidentiality requirements of papers, data, and
author replication packages.
