# Contributing

Contributions are welcome through GitHub Issues and pull requests.

1.  Open an issue before making a large behavioral change.
2.  Create a focused branch and preserve backward compatibility when
    practical.
3.  Add or update tests for every code change.
4.  Run `devtools::test()` and `devtools::check()` locally.
5.  Do not commit papers, supplements, restricted data, author archives,
    credentials, or generated research outputs.

Paper-specific decisions belong in a project’s `replication.yml`, not in
the package’s general-purpose functions. New design modules should state
their estimand, assumptions, inference choices, and required human
checks.
