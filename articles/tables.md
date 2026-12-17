# Tables in csasdown

csasdown makes tables with
[flextable](https://ardata-fr.github.io/flextable-book/). This vignette
covers the basics, common formatting tasks and the CSAS accessibility
rules for tables.

## Why flextable?

csasdown now produces Word documents rather than PDFs through LaTeX.
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) and
kableExtra were designed mostly for LaTeX. In Word, `kable()` gives you
little control over column widths and styling, and kableExtra doesn’t
work at all. flextable is designed for Word output and is fully
supported in csasdown.

## Recommended defaults

The `index.Rmd` in each csasdown skeleton sets flextable defaults that
match the CSAS table style:

``` r

library(flextable)

set_flextable_defaults(
  font.size = 10,
  padding.left = 3,
  padding.right = 3,
  padding.top = 1,
  padding.bottom = 1,
  na_str = "-",
  theme_fun = "theme_booktabs"
)
```

The examples below use these defaults.

## A basic table

``` r

df <- data.frame(a = 1:3, b = c("x", "y", "z"))

flextable(df) |>
  autofit()
```

| a   | b   |
|-----|-----|
| 1   | x   |
| 2   | y   |
| 3   | z   |

## Captions and cross-references

Give the chunk a label and a `tab.cap`:

```` markdown
```{r catch-table, tab.cap = "Catch by year."}
flextable(catch_data)
```
````

Reference the table in the text with `Table \@ref(tab:catch-table)`.
csasdown numbers tables automatically, and restarts the numbering in
each appendix (Table A.1, A.2, …) when you start the appendix with
[`new_appendix()`](https://pbs-assess.github.io/csasdown/reference/new_appendix.md).

[`flextable::set_caption()`](https://davidgohel.github.io/flextable/reference/set_caption.html)
works too, but don’t use both: if a chunk has both, `tab.cap` wins.

## Prepare the data first

Do your data manipulation before calling
[`flextable()`](https://davidgohel.github.io/flextable/reference/flextable.html),
and keep the flextable code for formatting only:

``` r

data.frame(a = 1:3, b = 1:3) |>
  dplyr::mutate(total = a + b) |>
  flextable()
```

| a   | b   | total |
|-----|-----|-------|
| 1   | 1   | 2     |
| 2   | 2   | 4     |
| 3   | 3   | 6     |

## Column names

The simplest way to set column names is to rename the columns in the
data:

``` r

data.frame(old_name = 1:3) |>
  dplyr::rename(`New name` = old_name) |>
  flextable()
```

| New name |
|----------|
| 1        |
| 2        |
| 3        |

Or relabel the header without changing the data:

``` r

data.frame(old_name = 1:3) |>
  flextable() |>
  set_header_labels(old_name = "New name")
```

| New name |
|----------|
| 1        |
| 2        |
| 3        |

## Formatting numbers

### Years

flextable formats integers with a thousands separator, so 2002 shows as
“2,002”. Either remove the separator:

``` r

data.frame(Year = 2001:2003, Catch = c(1250.4, 980.2, 1102.9)) |>
  flextable() |>
  colformat_num(j = "Year", big.mark = "")
```

| Year | Catch   |
|------|---------|
| 2001 | 1,250.4 |
| 2002 | 980.2   |
| 2003 | 1,102.9 |

or convert the column to character first with
[`as.character()`](https://rdrr.io/r/base/character.html).

### Decimal places and percentages

``` r

data.frame(Survey = c("A", "B", "C"), Coverage = c(100, 25, 72)) |>
  flextable() |>
  colformat_double(j = "Coverage", digits = 0, suffix = "%")
```

| Survey | Coverage |
|--------|----------|
| A      | 100%     |
| B      | 25%      |
| C      | 72%      |

### Missing values

The recommended defaults show missing values as “-”. To override that
for specific columns:

``` r

data.frame(value = c(1.2, NA, 3.4), label = c("A", NA, "C")) |>
  flextable() |>
  colformat_double(j = "value", na_str = "not sampled") |>
  colformat_char(j = "label", na_str = "unknown")
```

| value       | label   |
|-------------|---------|
| 1.2         | A       |
| not sampled | unknown |
| 3.4         | C       |

## Column widths and alignment

[`autofit()`](https://davidgohel.github.io/flextable/reference/autofit.html)
sizes columns to their content, which is often enough. To set widths
yourself, use
[`width()`](https://davidgohel.github.io/flextable/reference/width.html).
Units are inches by default. Fixed widths make long text wrap. Don’t
combine
[`width()`](https://davidgohel.github.io/flextable/reference/width.html)
with `set_table_properties(layout = "autofit")`.

``` r

data.frame(Species = c("Pacific Cod", "Lingcod"), Notes = c(
  "Survey index used as the primary abundance index.",
  "Commercial CPUE only."
)) |>
  flextable() |>
  width(j = c("Species", "Notes"), width = c(1.2, 3)) |>
  valign(valign = "top", part = "body")
```

| Species     | Notes                                             |
|-------------|---------------------------------------------------|
| Pacific Cod | Survey index used as the primary abundance index. |
| Lingcod     | Commercial CPUE only.                             |

Other useful functions:

- `align(j = 2, align = "right", part = "body")`: horizontal alignment.
- `valign(valign = "top", part = "body")`: vertical alignment (the
  default is centred).
- `padding(padding.bottom = 5, part = "body")`: extra space between
  rows, useful for tables of text.

## Italics, superscripts and other markup

LaTeX in table cells doesn’t work in Word. For Markdown in cells, use
[`ftExtra::colformat_md()`](https://ftextra.atusy.net/reference/colformat_md.html)
(from the ftExtra package):

``` r

data.frame(Species = c("*Gadus macrocephalus*", "*Ophiodon elongatus*"), Area = c("5A", "3C^1^")) |>
  flextable() |>
  ftExtra::colformat_md()
```

| Species             | Area |
|---------------------|------|
| Gadus macrocephalus | 5A   |
| Ophiodon elongatus  | 3C1  |

## Accessibility

CSAS accessibility guidance requires tables to:

- have no merged cells,
- be simple and rectangular, and
- have a clear header for every column.

flextable can merge cells and build multi-level headers
([`merge_v()`](https://davidgohel.github.io/flextable/reference/merge_v.html),
[`merge_h()`](https://davidgohel.github.io/flextable/reference/merge_h.html),
[`add_header_row()`](https://davidgohel.github.io/flextable/reference/add_header_row.html),
etc.), but don’t use those features in CSAS documents.

## Wide tables

If a table is too wide for the page:

- reduce the number of columns,
- split it into several tables,
- shorten the column names, or
- put it on a landscape page.

For a landscape page, wrap the chunk in officedown’s block macros:

```` markdown
<!---BLOCK_LANDSCAPE_START--->

```{r wide-table, tab.cap = "A wide table."}
flextable(wide_data)
```

<!---BLOCK_LANDSCAPE_STOP--->
````

csasdown keeps landscape pages Letter size, keeps the footers and
continues the page numbering.

## Back-to-back tables

Word puts no space between one table and the next table’s caption. Add
an empty paragraph between them with `\` on a line of its own:

```` markdown
```{r table-1, tab.cap = "First table."}
flextable(df1)
```

\

```{r table-2, tab.cap = "Second table."}
flextable(df2)
```
````

## Converting tables from csasdowntex

Tables written with `csas_table()` or `kable()` for csasdowntex need to
be rewritten for flextable. There’s no automatic conversion, but most
tables map over fairly directly. For example:

``` r

csas_table(
  df,
  caption = "Catch by year.",
  col_names = c("Year", "Catch (t)"),
  align = c("l", "r")
)
```

becomes:

```` markdown
```{r catch-table, tab.cap = "Catch by year."}
flextable(df) |>
  set_header_labels(values = c("Year", "Catch (t)")) |>
  colformat_num(j = 1, big.mark = "") |>
  align(j = 2, align = "right", part = "all")
```
````

The `(\#tab:label)` caption suffix from kable isn’t needed; the chunk
label is the reference.

See also
<https://pbs-assess.github.io/csasdown/articles/transitioning-from-csasdowntex.html>
for the rest of the conversion.

## More help

The [flextable book](https://ardata-fr.github.io/flextable-book/) covers
everything flextable can do.
