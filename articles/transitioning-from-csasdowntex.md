# Transitioning from csasdowntex (LaTeX) to csasdown (.docx)

The original csasdown produced PDF output through LaTeX. That package is
now [csasdowntex](https://github.com/pbs-assess/csasdowntex). The
current csasdown produces Word (.docx) files, which CSAS requires for
new Research Documents and Science Responses.

Most of an existing project carries over unchanged: R chunks, Markdown
text, citations, cross-references and the bookdown multi-file layout.
The main changes are to the YAML in `index.Rmd`, the abstract, tables
and any raw LaTeX.

This vignette focuses on Research Documents. The same ideas apply to the
other document types.

## Recommended approach

Don’t convert the old project in place. Start a fresh project and move
your content into it in sections so you can debug any issues as you go.

``` r

csasdown::draft("resdoc", directory = "my-resdoc")
```

Then:

1.  Fill in the YAML in the new `index.Rmd` from your old one (see
    [YAML](#yaml)).
2.  Copy over your `bib/`, `data/`, `figs/` and R scripts.
3.  Copy your chapter `.Rmd` files and list them in `_bookdown.yml`.
    Keep the new `98-references.Rmd` and model your appendices on the
    new `99-appendix.Rmd`.
4.  Move the abstract into the first chapter file (see
    [Abstract](#abstract)).
5.  Replace `csas_table()`/`kable()` tables with flextable (see
    [Tables](#tables)).
6.  Search for leftover LaTeX (`\clearpage`, `\textit{}`,
    `\begin{table}`, etc.) and replace it (see [Raw LaTeX](#raw-latex)).
7.  Render with
    [`csasdown::render()`](https://pbs-assess.github.io/csasdown/reference/render.md)
    and fix problems one at a time.

## YAML

csasdown checks the YAML in `index.Rmd` against the skeleton before
rendering. If a field is missing, the error message names it. The
quickest check is
[`csasdown::check_yaml()`](https://pbs-assess.github.io/csasdown/reference/check_yaml.md).

### Fields that were renamed

| csasdowntex | csasdown |
|----|----|
| `title` | `english_title` |
| `address` | `english_address` |
| `region` | `english_region` |
| `output: csasdowntex::resdoc_pdf` | `output: csasdown::resdoc_docx` |
| `knit: (function(input, ...) csasdowntex::render())` | `knit: (function(input, ...) csasdown::render())` |

`french_title`, `french_address`, `french_region`, `year`, `author` and
`bibliography` keep their names.

### Fields that were removed

- **`author_list` and `citation_other_language`**: csasdown builds the
  citations in both languages from `author`. Write `author` as before,
  with superscript affiliation numbers.
- **`month`, `report_number`, `isbn`, `cat_no`**: CSAS fills in the
  month, report number, ISBN, catalogue number and DOI at the end, which
  they can now do easily in the .docx. Pages i–ii have those spots blank
  on purpose.
- **`abstract` and `french_abstract`**: the abstract now goes in the
  body (next section).
- **`header`, `show_continued_text`** and the `resdoc_pdf()` options
  **`copy_sty`, `line_nums`, `line_nums_mod`, `lot_lof`,
  `draft_watermark`, `include_section_nums`, `highlight`**: these were
  LaTeX-specific. Delete them. Word’s own tools cover line numbers and
  watermarks if a reviewer wants them.
- **`header-includes`**: LaTeX packages don’t apply.

Language is still set with `french: true` or `false` under the output
format.

## Abstract

In a Research Document, the abstract is the first section of the first
chapter file after `index.Rmd`, not a YAML field. The first top-level
heading in that file must be `# ABSTRACT` (or `# RÉSUMÉ` in French), or
the render stops with an error:

``` markdown
# ABSTRACT

Here is the abstract text. Must not be more than 1/2 page (roughly 400 words).

\newpage

# INTRODUCTION
```

Everything up to the next top-level heading becomes the abstract. You
can also keep the abstract in its own file, as long as that file is
listed first after `index.Rmd` in `_bookdown.yml`.

Technical, Manuscript and Data Reports still take the abstract from the
YAML (`abstract:` and `french_abstract:`).

## The setup chunk

Most of the old `setup` chunk in `index.Rmd` existed to switch between
LaTeX and Word. You can drop the `is_latex_output()` branches,
`fig.pos`, and the separate figure and cache folders for PDF and docx.
The new skeleton’s setup chunk is a good starting point:

``` r

knitr::opts_chunk$set(
  fig.width = 6,
  out.width = "80%",
  fig.asp = 1 / 1.618,
  dpi = 200
)
```

Replace [`library(csasdowntex)`](https://rdrr.io/r/base/library.html)
with [`library(csasdown)`](https://pbs-assess.github.io/csasdown/), and
add [`library(flextable)`](https://ardata-fr.github.io/flextable-book/).

## Page breaks

Use `\newpage` instead of `\clearpage`.

## Figures

Chunks that make plots work as before, including `fig.cap` and
`Figure \@ref(fig:chunk-label)`. Size them with `fig.width`, `fig.asp`
and `out.width`. With the default `out.width = "80%"`, `fig.width = 8`
gives roughly a full-width figure.

For an existing image file, the aspect ratio comes from the file. Set
the size with `out.width` as a string with units, such as `"80%"` or
`"6in"`. A bare number means pixels, and `fig.width`/`fig.height` have
no effect:

```` markdown
```{r my-figure, fig.cap = "My figure caption.", out.width = "80%"}
knitr::include_graphics("figs/my-figure.png")
```
````

## Tables

csasdowntex used `csas_table()`, a wrapper around
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) and
kableExtra. Neither works well in Word in terms of being able to match
CSAS styling requirements. Use
[flextable](https://ardata-fr.github.io/flextable-book/) instead. The
skeleton sets flextable defaults that match the CSAS table style:

``` r

flextable::set_flextable_defaults(
  font.size = 10,
  padding.left = 3,
  padding.right = 3,
  padding.top = 1,
  padding.bottom = 1,
  na_str = "-",
  theme_fun = "theme_booktabs"
)
```

A `csasdowntex::csas_table()` call like this:

``` r

csasdowntex::csas_table(df, caption = "Table caption goes here.", col_names = c("Year", "Catch (t)"))
```

becomes:

```` markdown
```{r my-table}
flextable(df) |>
  set_caption(caption = "Table caption goes here.") |>
  set_header_labels(values = c("Year", "Catch (t)"))
```
````

Reference it with `Table \@ref(tab:my-table)`, where `my-table` is the
chunk label. The `(\#tab:label)` caption suffix from kable isn’t needed.

Commonly used flextable functions:

``` r

flextable(df) |>
  set_table_properties(layout = "autofit") |>    # don't combine with width()
  set_caption(caption = "Table caption goes here.") |>
  set_header_labels(values = c("Column 1", "Column 2")) |>
  width(width = c(4, 3), unit = "cm") |>         # fixed column widths; forces text wrapping
  padding(padding.bottom = 5, part = "body") |>  # extra space between rows of text tables
  align(j = 2, align = "right", part = "body") |>
  valign(valign = "top", part = "body") |>       # default is centred
  ftExtra::colformat_md()                        # Markdown inside cells
```

Things to watch for:

- **Year columns** are formatted like other numbers, so 2002 shows as
  “2,002”. Convert them with
  [`as.character()`](https://rdrr.io/r/base/character.html) first, or
  use `colformat_num(j = "Year", big.mark = "")`.
- **LaTeX in cells** (e.g., `\textit{}` or `$\alpha$`) won’t render. Use
  Markdown with
  [`ftExtra::colformat_md()`](https://ftextra.atusy.net/reference/colformat_md.html),
  or flextable’s
  [`as_paragraph()`](https://davidgohel.github.io/flextable/reference/as_paragraph.html)
  with
  [`as_i()`](https://davidgohel.github.io/flextable/reference/as_i.html),
  [`as_sup()`](https://davidgohel.github.io/flextable/reference/as_sup.html),
  etc.
- **Back-to-back tables** have no space between the first table and the
  second table’s caption. Add a blank line between them with `\` on its
  own line.

## Appendices

csasdowntex started the appendices with `\Appendices` (or
`# (APPENDIX) Appendix {-}`). csasdown instead uses
[`new_appendix()`](https://pbs-assess.github.io/csasdown/reference/new_appendix.md)
in each appendix heading:

``` markdown
\newpage

# APPENDIX `r new_appendix()`. BIOLOGICAL DATA {#app:biology}
```

[`new_appendix()`](https://pbs-assess.github.io/csasdown/reference/new_appendix.md)
returns the next letter (A, B, …) and restarts figure, table and
equation numbering for that appendix (Figure A.1, Table B.2, etc.).
Reference an appendix with `Appendix \@ref(app:biology)`. Start each
appendix on a new page with `\newpage`.

## References

Citations (`[@key]`, `@key`) and `.bib` files work as before. Use the
`98-references.Rmd` from the new skeleton, which places the bibliography
with:

``` markdown
# REFERENCES CITED {-}

<div id="refs" custom-style = "citation"></div>
```

Keep it before the appendices.

If a DOI in your `.bib` file contains `<` or `>`, replace them with
`&lt;` and `&gt;`. csasdown checks for this, because raw angle brackets
break the Word output.

## Equations

LaTeX math works in Word. Equations are numbered only if they have a
label:

``` markdown
\begin{equation}
  W = a L^b
  (\#eq:length-weight)
\end{equation}
```

Reference it with `Equation \@ref(eq:length-weight)`. Inline math
(`$\beta$`) works as before.

## Landscape pages

Instead of LaTeX’s `landscape` environment, use officedown’s block
macros:

``` markdown
<!---BLOCK_LANDSCAPE_START--->

Wide table or figure here.

<!---BLOCK_LANDSCAPE_STOP--->
```

csasdown keeps these pages Letter size, keeps the footers and continues
the page numbering.

## Raw LaTeX

Raw LaTeX in the text is dropped in Word output, usually without any
warning. Search your `.Rmd` files for backslashes and replace what you
find:

| LaTeX | Markdown |
|----|----|
| `\clearpage`, `\pagebreak` | `\newpage` |
| `\textit{x}`, `\emph{x}` | `*x*` |
| `\textbf{x}` | `**x**` |
| `\textsuperscript{x}` | `^x^` |
| `\textsubscript{x}` | `~x~` |
| `\vspace{}`, `\noindent`, `\medskip` | remove |
| `\begin{table}`, `\begin{tabular}` | flextable |
| `\begin{figure}`, `\includegraphics` | [`knitr::include_graphics()`](https://rdrr.io/pkg/knitr/man/include_graphics.html) |
| `\begin{landscape}` | officedown block macros (above) |
| `\label{}`, `\ref{}` | `{#sec:label}` and `\@ref(sec:label)` |

Math (`$...$`, `\begin{equation}`) is the exception; it’s converted to
Word equations.

## Lists

Numbered and bulleted lists work as before. CSAS styles don’t support
nested list items. Apply the List Number 2 or List Bullet 2 style in
Word afterwards if you need them.

## After rendering

The .docx is written to `_book/`. Open it in Word and check it against
the CSAS formatting checklist before submitting. Small manual fixes in
Word are fine at the end. Make larger changes in the `.Rmd` files so the
document stays reproducible.

## Still using csasdowntex

csasdowntex is still fine for reproducing older reports. You can also
still use it for Technical Reports, since they aren’t CSAS documents.
However, the Technical Report publications team prefers .docx
submissions, so we encourage using csasdown unless you have formatting
needs that only csasdowntex can meet. Don’t use csasdowntex for new CSAS
Research Documents or Science Responses.
