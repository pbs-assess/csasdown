# csasdown <img src="man/figures/logo.png" align="right" height="138" alt="csasdown" />

> Reproducible CSAS Reports

<!-- badges: start -->
[![R-CMD-check](https://github.com/pbs-assess/csasdown/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/pbs-assess/csasdown/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

csasdown is an R package for producing reproducible CSAS-compliant documents using R Markdown. It supports the preparation of Research Documents, Science Responses, Fisheries Science Advisory Reports, and Technical Reports, Manuscript Reports and Data Reports, with output generated as .docx files.

The package enforces formatting requirements set by the [Canadian Science Advisory Secretariat (CSAS)](https://www.dfo-mpo.gc.ca/csas-sccs/index-eng.htm), includes built-in bilingual (English/French) support, and meets accessibility standards required for CSAS submissions. 
For Technical Reports, Manuscript Reports and Data Reports, the package enforces formatting requirements set by the [DFO Library](https://science-libraries.canada.ca/eng/fisheries-oceans/) and described in the [Guide for the Production of Fisheries and Oceans Canada Science Report Series](https://cat.fsl-bsf.scitech.gc.ca/record=b4083317~S1).

The original csasdown, which focused on LaTeX and PDF output, is still available as [csasdowntex](https://github.com/pbs-assess/csasdowntex). It can be used to reproduce older reports or to create Technical Reports, although we encourage making Technical Reports as .docx files with csasdown unless you have specific formatting needs. Do not use csasdowntex for new CSAS Research Documents or Science Responses.

*Ce fichier README est également [disponible en français](README-FR.md).*

## Features

- 📄 **Seven document types**: Research Documents, Fisheries Science Advisory Reports (FSARs), Science Responses (SRs), Technical Reports, Manuscript Reports, and Data Reports
- 🔄 **Reproducible workflow**: Use R Markdown to go from data to document in a reproducible pipeline
- 🎨 **CSAS-compliant formatting**: Produce Word .docx files that use the official styles
- 🌍 **Bilingual support**: English and French language configurations
- ♿ **Accessibility**: Built with accessibility standards in mind
- 📚 **Multi-file support**: Organize large documents across multiple R Markdown files
- 📊 **Automatic numbering**: Figures, tables, and cross-references handled automatically
- 📖 **Bibliography management**: Integrated citation and reference formatting
- ∑ **Mathematical equations**: Appropriate formatting of mathematical equations

## 📦 Installation

Install the development version from GitHub:

``` r
# Using pak (recommended)
pak::pak("pbs-assess/csasdown")

# Or using remotes
remotes::install_github("pbs-assess/csasdown")
```

## 🚀 Quick Start

### Create a new Research Document

Create a new Research Document in the current working directory:

``` r
csasdown::draft("resdoc")
```

Or specify an existing custom directory:

``` r
csasdown::draft("resdoc", directory = "my-research-doc")
```

### Create a Fisheries Science Advisory Report (FSAR)

``` r
csasdown::draft("fsar")
```

### Create a Technical Report

``` r
csasdown::draft("techreport")
```

### Create a Manuscript Report

``` r
csasdown::draft("manureport")
```

### Create a Data Report

``` r
csasdown::draft("datareport")
```

### Create a Science Response

``` r
csasdown::draft("sr")
```

### Render your document

Open `index.Rmd` and click the "Knit" button in RStudio, or run:

``` r
csasdown::render()
```

Your compiled .docx file will appear in the `_book/` directory.

## 📁 Project Structure

After running `csasdown::draft()`, your project will contain:

### Core Files

- **`index.Rmd`**
  Main file containing YAML metadata (title, authors, dates). This is where you configure document-wide settings.

- **`_bookdown.yml`**
  Configuration file specifying the order of R Markdown files to merge, output filename, and other bookdown settings.

- **`01-introduction.Rmd`, `02-methods.Rmd`, etc.**
  Chapter files for your document. Add, remove, or rename these as needed, updating `_bookdown.yml` to match.

- **`99-references.Rmd`**
  Placeholder for the bibliography section (automatically populated from your .bib file).

### Supporting Directories

- **`figs/`**
  Store external figures and images here. Reference them in your .Rmd files with relative paths.

- **`data/`**
  Store data files (.csv, .rds, etc.) used in your analysis.

- **`csl/`**
  Citation Style Language files for formatting your bibliography.

- **`bib/`**
  BibTeX files containing your references (e.g., `refs.bib`).

### Output

- **`_book/`**
  Generated directory containing your compiled .docx file and intermediate files.

## Document Types

- Research Documents in English and French
- Technical Reports in English and French
- Manuscript Reports in English and French
- Data Reports in English and French
- Fisheries Science Advisory Reports in English and French
- Science Responses in English

## Writing a Report

### Modify YAML metadata

Edit the YAML header in `index.Rmd` to customize:
- Title
- Author names and affiliations
- Report numbers and dates
- Language settings

### Add chapters

1. Create a new `.Rmd` file (e.g., `03-results.Rmd`)
2. Add it to `_bookdown.yml` in the desired order. For example:
```yaml
rmd_files:
  - "index.Rmd"
  - "01-introduction.Rmd"
  - "02-methods.Rmd"
  - "03-results.Rmd"
  - "99-references.Rmd"
```

### Figures

Use R code chunks with captions:

````markdown
```{r my-figure, fig.cap="My figure caption."}
plot(year, abundance)
```
````

Reference with `Figure \@ref(fig:my-figure)`.

Include an existing figure:

````markdown
```{r my-other-figure, fig.cap="My other figure caption."}
knitr::include_graphics("figs/myfigure.png", dpi = NA)
```
````

The aspect ratio comes from the image file. Set the size with `out.width` as a string with units, e.g., `out.width = "80%"` or `out.width = "6in"`. A plain number such as `out.width = 6` means pixels, and `fig.width`/`fig.height` have no effect on existing images.

### Tables

Create a table:

````markdown
```{r my-table, tab.cap = "My table caption."}
flextable::flextable(data)
```
````

Reference with `Table \@ref(tab:my-table)`.

See the [tables vignette](https://pbs-assess.github.io/csasdown/articles/tables.html) for formatting, column widths, accessibility requirements and converting `kable()` tables.

### Landscape pages

Put wide tables or figures on landscape pages with officedown's block macros:

```markdown
<!---BLOCK_LANDSCAPE_START--->

Landscape content here.

<!---BLOCK_LANDSCAPE_STOP--->
```

csasdown sets these pages to Letter size, keeps the footers, and continues the page numbering.

### Math

Create an equation:

```markdown
\begin{equation}
  1 + 1 = 2
  (\#eq:example-eq)
\end{equation}
```

Reference with `Equation \@ref(eq:example-eq)`.

Inline math:

```markdown
The symbol $\beta$ represents ...
```

### References

Include citations:

```markdown
A statement [e.g., @Smith2024; @Johnson2025]. @Johnson2025 said this.
```

Turns into:

> A statement (e.g., Smith et al. 2024, Johnson et al. 2025). Johnson et al. (2025) said this.

With entries in the bibliography at the end.

### Appendices

Start an appendix:

```markdown
# APPENDIX `r new_appendix()`. ADDITIONAL ANALYSES {#app:additional}
```

Reference with `Appendix \@ref(app:additional)`

## Under the Hood

csasdown uses a multi-stage rendering pipeline:

1. [**bookdown**](https://bookdown.org/) merges multiple R Markdown files
2. [**officedown**](https://davidgohel.github.io/officedown/) converts to Word with CSAS styles
3. [**officer**](https://davidgohel.github.io/officer/) post-processes the document (injects frontmatter, replaces bookmarks, and assembles the final document)

## Transitioning from LaTeX csasdown to .docx csasdown

See the [transition vignette](https://pbs-assess.github.io/csasdown/articles/transitioning-from-csasdowntex.html) for how to move a project from the older LaTeX-based csasdown (csasdowntex) to csasdown with .docx output.

You can still use [csasdowntex](https://github.com/pbs-assess/csasdowntex) for Technical Reports, since they are not CSAS documents. However, the Technical Report publications team prefers .docx submissions, so we encourage using csasdown unless you have formatting needs that only csasdowntex can meet.

## Contributing

Questions, bug reports, and feature requests are welcome on the [GitHub issue tracker](https://github.com/pbs-assess/csasdown/issues). See the [contributing guide](.github/CONTRIBUTING.md) for how to contribute code or documentation.

Please note that the csasdown project is released with a [Contributor Code of Conduct](.github/CODE_OF_CONDUCT.md). By contributing to this project, you agree to abide by its terms.

## License

This package is licensed under the MIT License.

## 🙏 Acknowledgments

csasdown builds on the original [csasdown](https://github.com/pbs-assess/csasdown) package and the excellent [bookdown](https://bookdown.org/), [officedown](https://davidgohel.github.io/officedown/), and [officer](https://davidgohel.github.io/officer/) packages.
