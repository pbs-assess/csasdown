# csasdown development version

* Support landscape pages from officedown's `<!---BLOCK_LANDSCAPE_START--->` /
  `<!---BLOCK_LANDSCAPE_STOP--->` macros. Section breaks in the content now use
  Letter size and the document's margins, keep the footers, and no longer
  break the page numbering in Research Documents and reports. #24

* Fix figure captions given as R objects (e.g., `fig.cap = my_cap`), which
  errored, and `fig.cap = I(my_cap)`, which warned and skipped a number in the
  automatic figure alt text. #53

* Warn when `out.width` or `out.height` is a small number such as `6.5`, which
  knitr interprets as pixels rather than inches. #53

* Warn when `out.height` is a percentage, which Word takes relative to the
  text width and which distorts the figure. #53

* Require officedown >= 0.4.3. Older versions error on `out.width` values with
  units (e.g., `"6.5in"`) and scale included images by `fig.width`/`fig.height`
  rather than the image's own aspect ratio. #53

* Add `french` argument to `draft()`. `draft("fsar", french = TRUE)` and
  `draft("fsrr", french = TRUE)` set `french: true` and use French section
  headings and French context placeholder text. English FSAR/FSRR drafts no
  longer include the unused `01-fsar-FR.Rmd`.

* Render FSAR/FSRR documents in French when `french: true`: French title,
  region, short title, CSA address, "CONTEXTE" heading, back matter, citation
  order, and a French reference template with French headers and logo. #52

* Use "Tableau" instead of "Table" for table captions in French documents. #52

* Use the FSRR ISSN and catalogue numbers (Fs70-7) in FSRR back matter instead
  of the FSAR ones.

* Fix missing spaces in frontmatter text, such as between authors on the tech
  report cover page.

* Require the resdoc abstract section to be the first top-level heading
  (`# ABSTRACT`, or `# RÉSUMÉ` in French) and give a clearer error message
  when it is missing.

* Right-align equation numbers in Word output and restart equation numbering in
  each appendix (A.1, A.2, ...), including `Equation \@ref()` cross-references.
  Add an appendix equation example to the resdoc skeleton. #35

* Fix FSAR/FSRR headers and footers appearing only on every second page by
  turning off Word's different odd and even pages setting. #49

* Apply the CSAS table cell styles (`Caption-Table` header, `BodyText` body) to
  flextable tables whose XML contains whitespace between tags, as in FSAR/FSRR.
  #49

* Add a formatted list of meeting participants table (name, role, affiliation)
  to the FSAR/FSRR skeletons. #49

* Add an abstract and table of contents to technical reports. #48 #33

* Fix #45.

* Parse newline-separated Technical Report authors even when the display
  byline omits a final conjunction.

* Escape the accented French citation text in `R/render.R` so the package code
  remains ASCII-portable.

* Add FSRR drafting and rendering by reusing the FSAR pipeline with
  response-specific context, header, and citation text.

* Allow appendix section headers to omit a period after the letter
  (although CSAS style is to have these periods). #46

## csasdown 0.0.0.90027

* Remove the Inuktitut citation field and generated section from FSAR templates.

* Move `<div id="refs"></div>` into the FSAR template so it can be placed before
  an optional Appendix.
  
* Treat `link-citations` as an optional YAML field during validation.

## csasdown 0.0.0.90026

* Fix bug discovered in `fix_missing_namespaces()` when
  running unit tests.

## csasdown 0.0.0.90025

* Switch from `utils::zip()` to `zip::zip()` to avoid potential
  zip failures. #44

## csasdown 0.0.0.90024

* Add automatic CSAS figure alt text for numbered figures rendered through
  knitr chunk options, replacing custom `fig.alt` values with a warning when
  needed to keep alt text aligned with CSAS formatting conventions.

## csasdown 0.0.0.90022

* Rework resdoc abstract handling to capture and evaluate the abstract from a
  temporary `{abstract}` knitr engine sidecar file, insert it into frontmatter
  via bookmark markdown replacement, and avoid extracting/removing abstract
  content from rendered Word output.

## csasdown 0.0.0.90021

* Optimize bookmark markdown replacement by vectorizing conversions through a 
  single `rmarkdown::pandoc_convert()` call and reducing repeated docx zip/unzip 
  work during multi-bookmark updates.

## csasdown 0.0.0.90020

* Fix resdoc frontmatter region and year substitution by replacing the
  cover-page header bookmarks instead of trying to edit the document body.

## csasdown 0.0.0.90019

* Add auto-detection of aspect ratio for external png/jpeg figures. #25

## csasdown 0.0.0.90018

* Speed up Res Doc rendering by switching the frontmatter/content
  merge from `officer::body_import_docx()` to `officer::body_add_docx()`.
  Note that this does not preserve the Roman numeral page numbers in the
  frontmatter. For now, this will have to be manually fixed after the fact.
  This switch speeds up rendering time of large documents by ~10 fold. #22

## csasdown 0.0.0.90017

* Add example of how to include an externally created .png figure with the 
  correct aspect ratio. See the Res Doc draft example template.
  <https://github.com/pbs-assess/csasdown/blob/main/inst/rmarkdown/templates/resdoc/skeleton/01-introduction.Rmd>

## csasdown 0.0.0.90016

* Speed up `fix_table_cell_styles_xml()` on documents with many tables
  by optimizing regular expression searches on table cell XML. #22

## csasdown 0.0.0.90015

* Enhance documentation.

* Detect raw `<`/`>` in `.bib` `doi` fields before rendering and raise a clear
  error pointing to file/line and the `&lt;`/`&gt;` fix. #19

* Display positive affirmations on successful rendering. :)

* Use `csl/csas-french.csl` automatically when `french: true` is set in docx
  output options. #21

* Fix missing spacing between `Body Text` paragraphs in Tech Reports. #20

* Fix rendering of FSARs (was missing a .docx file). #18

* Allow numeric years etc. in YAML. #5

* Eliminate warning on render of tech report. #10

* Fix styles in French figure captions. #8

* Add Science Response template. English only at first.

* Simplified to only need an `authors` YAML field. Translation and the author
  list parsing are done internally.
  
* Added vertical space between author addresses.

* Fixed pandoc compatibility by detecting version and using `--syntax-highlighting=none`
  for pandoc >= 3.8 or `--no-highlight` for older versions.
