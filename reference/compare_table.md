# Compare a tidy table of replicated and published values

Compare a tidy table of replicated and published values

## Usage

``` r
compare_table(benchmark, replication, key, digits = 3L, exact = character())
```

## Arguments

- benchmark:

  Data frame containing matching keys and a numeric \`value\`.

- replication:

  Data frame containing the same keys and a numeric \`value\`.

- key:

  Character vector naming the matching columns.

- digits:

  Number of published decimal places.

- exact:

  Optional row labels requiring exact comparison. Reserved for
  project-specific comparison extensions.
