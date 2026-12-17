# Contributing to csasdown

## Getting help and reporting problems

Ask questions, report bugs, and request features on the [GitHub issue
tracker](https://github.com/pbs-assess/csasdown/issues). For bugs,
please include a minimal example (e.g., a
[`csasdown::draft()`](https://pbs-assess.github.io/csasdown/reference/draft.md)
project with the smallest change that shows the problem), the output of
[`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html), and the
document type.

## Contributing code or documentation

1.  Open an issue first for anything beyond a small fix so we can
    discuss the approach.

2.  Fork the repository and create a branch.

3.  Install the development version and run the tests:

    ``` r

    devtools::install(quick = TRUE, upgrade = FALSE)
    devtools::test()
    ```

4.  If you change roxygen comments, run `devtools::document()`.

5.  Add a bullet to `NEWS.md` describing user-facing changes.

6.  Increase the development version in `DESCRIPTION` (e.g.,
    `0.0.0.90037` to `0.0.0.90038`).

7.  Open a pull request that references the issue.

## Code of conduct

Please note that this project is released with a [Contributor Code of
Conduct](https://pbs-assess.github.io/csasdown/CODE_OF_CONDUCT.md). By
contributing to this project, you agree to abide by its terms.
