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

## Five-minute workflow

Keep each paper and its replication package in a local folder. These
inputs are copied into the generated project and should not be committed
to a public repository.

``` r

library(paperrep)

init_replication(
  paper = "paper.pdf",
  package = "author-replication.zip",
  output = "work/my-paper"
)
```

Next:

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
- PDF extraction and optional AI proposals are treated as candidates,
  not ground truth.
- Input papers, supplements, data, and author packages remain local by
  default.
- The repository does not contain the paper-specific materials used to
  develop the package.
- Optional OpenAI assistance requires `OPENAI_API_KEY`, an explicit
  model, and uses `store: false`. All proposals remain pending human
  review.

## Command-line interface

Repository contributors can also use:

``` sh
Rscript replicate.R init --paper paper.pdf --package package.zip --output work/my-paper
Rscript replicate.R generate --config work/my-paper/replication.yml
Rscript replicate.R verify --config work/my-paper/replication.yml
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
