count_fixed_matches <- function(x, pattern) {
  matches <- gregexpr(pattern, x, fixed = TRUE)[[1]]
  if (identical(matches[1], -1L)) {
    return(0L)
  }
  length(matches)
}

test_that("fix_table_cell_styles_xml applies expected table cell styles", {
  xml <- paste0(
    '<w:document><w:body><w:tbl>',
    '<w:tr><w:tc><w:tcPr></w:tcPr><w:p><w:pPr><w:sz w:val="20"/><w:szCs w:val="20"/></w:pPr>',
    '<w:r><w:rPr><w:rFonts w:ascii="Helvetica" w:hAnsi="Helvetica" w:eastAsia="Helvetica" w:cs="Helvetica"/>',
    '</w:rPr><w:t>Header</w:t></w:r></w:p></w:tc></w:tr>',
    '<w:tr><w:tc><w:tcPr></w:tcPr><w:p><w:pPr><w:sz w:val="20"/><w:szCs w:val="20"/></w:pPr>',
    '<w:r><w:rPr><w:rFonts w:ascii="Helvetica" w:hAnsi="Helvetica" w:eastAsia="Helvetica" w:cs="Helvetica"/>',
    '</w:rPr><w:t>Body</w:t></w:r></w:p></w:tc></w:tr>',
    '</w:tbl></w:body></w:document>'
  )

  out <- csasdown:::fix_table_cell_styles_xml(xml)
  rows <- regmatches(out, gregexpr("<w:tr[^>]*>.*?</w:tr>", out, perl = TRUE))[[1]]

  expect_length(rows, 2L)
  expect_true(grepl('<w:pStyle w:val="Caption-Table"/>', rows[1], fixed = TRUE))
  expect_true(grepl('<w:pStyle w:val="BodyText"/>', rows[2], fixed = TRUE))
  expect_false(grepl('<w:sz w:val="20"/>', rows[1], fixed = TRUE))
  expect_false(grepl('<w:szCs w:val="20"/>', rows[1], fixed = TRUE))
  expect_true(grepl('<w:sz w:val="20"/>', rows[2], fixed = TRUE))
  expect_true(grepl('<w:szCs w:val="20"/>', rows[2], fixed = TRUE))
  expect_false(grepl('<w:rFonts w:ascii="Helvetica"', out, fixed = TRUE))
  expect_equal(count_fixed_matches(out, "<w:rFonts/>"), 2L)
  expect_false(grepl("\\\\1<w:pStyle", out, fixed = TRUE))
})

test_that("fix_table_cell_styles_xml is idempotent and de-duplicates styles", {
  xml <- paste0(
    '<w:document><w:body><w:tbl>',
    '<w:tr><w:tc><w:tcPr></w:tcPr><w:p><w:pPr>',
    '<w:pStyle w:val="Caption-Table"/><w:pStyle w:val="Caption-Table"/>',
    '</w:pPr><w:r><w:rPr><w:rFonts w:ascii="Helvetica" w:hAnsi="Helvetica" ',
    'w:eastAsia="Helvetica" w:cs="Helvetica"/></w:rPr><w:t>Header</w:t></w:r></w:p></w:tc></w:tr>',
    '</w:tbl></w:body></w:document>'
  )

  once <- csasdown:::fix_table_cell_styles_xml(xml)
  twice <- csasdown:::fix_table_cell_styles_xml(once)

  expect_identical(once, twice)
  expect_equal(count_fixed_matches(once, '<w:pStyle w:val="Caption-Table"/>'), 1L)
})

appendix_ref_xml <- function(heading) {
  paste0(
    '<w:document>',
    '<w:p><w:r><w:t>', heading, '</w:t></w:r></w:p>',
    '<w:p><w:r><w:t>Appendix</w:t></w:r>',
    '<w:r><w:t> </w:t></w:r><w:r><w:t>3</w:t></w:r></w:p>',
    '</w:document>'
  )
}

test_that("appendix section refs accept headings with or without a period", {
  headings <- c(
    "APPENDIX A. ADDITIONAL ANALYSES",
    "APPENDIX A ADDITIONAL ANALYSES"
  )

  for (heading in headings) {
    output <- csasdown:::fix_appendix_section_refs_xml(appendix_ref_xml(heading))

    expect_true(grepl('<w:t>A</w:t>', output, fixed = TRUE))
    expect_true(grepl(heading, output, fixed = TRUE))
  }
})

test_that("appendix section refs do not match alphanumeric appendix labels", {
  output <- csasdown:::fix_appendix_section_refs_xml(
    appendix_ref_xml("APPENDIX A1 ADDITIONAL ANALYSES")
  )

  expect_true(grepl('<w:t>3</w:t>', output, fixed = TRUE))
})

test_that("equation numbers are right-aligned and restart in appendices", {
  eq <- function(n) {
    paste0(
      "<m:oMath><m:r><m:t>y</m:t></m:r><m:r><m:t>  </m:t></m:r>",
      "<m:r><m:t>(</m:t></m:r><m:r><m:t>", n, "</m:t></m:r><m:r><m:t>)</m:t></m:r></m:oMath>"
    )
  }
  xml <- paste0(
    eq(1), "<w:t>See Equation (2).</w:t>",
    "<w:t>APPENDIX A</w:t>", eq(2), "<w:t>APPENDIX B</w:t>", eq(3)
  )
  out <- csasdown:::fix_equation_numbers_xml(xml)
  expect_equal(lengths(regmatches(out, gregexpr("<m:eqArr>", out))), 3)
  expect_match(out, "<m:t>A.1</m:t>", fixed = TRUE)
  expect_match(out, "<m:t>B.1</m:t>", fixed = TRUE)
  expect_match(out, "See Equation (A.1).", fixed = TRUE)
})

test_that("fix_section_breaks_xml normalizes officedown landscape sections", {
  sect <- function(body) paste0("<w:p><w:pPr><w:sectPr>", body, "</w:sectPr></w:pPr></w:p>")
  xml <- paste0(
    "<w:body>",
    sect('<w:footerReference w:type="default" r:id="rId9"/><w:pgMar w:top="1417"/><w:pgSz w:h="16838" w:w="11906" w:orient="portrait"/><w:type w:val="continuous"/><w:cols/>'),
    sect('<w:footerReference w:type="default" r:id="rId9"/><w:pgMar w:top="1417"/><w:pgSz w:h="11906" w:w="16838" w:orient="landscape"/><w:type w:val="oddPage"/><w:cols/>'),
    '<w:sectPr><w:footerReference w:type="default" r:id="rId13"/><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440"/></w:sectPr>',
    "</w:body>"
  )
  expect_equal(count_section_breaks_xml(xml), 2L)

  out <- fix_section_breaks_xml(xml)
  expect_false(grepl("rId9|1417|11906|oddPage|continuous", out))
  expect_equal(lengths(regmatches(out, gregexpr('r:id="rId13"', out))), 3L)
  expect_true(grepl('<w:pgSz w:w="12240" w:h="15840"/>', out, fixed = TRUE))
  expect_true(grepl('<w:pgSz w:w="15840" w:h="12240" w:orient="landscape"/>', out, fixed = TRUE))
  expect_equal(fix_section_breaks_xml(out), out)

  embedded <- fix_section_breaks_xml(out, refs = "none", restart_numbering = TRUE)
  expect_equal(lengths(regmatches(embedded, gregexpr("Reference", embedded))), 1L)
  expect_equal(lengths(regmatches(embedded, gregexpr('w:start="1"', embedded))), 1L)
  expect_equal(lengths(regmatches(embedded, gregexpr('w:fmt="decimal"', embedded))), 2L)

  single <- '<w:sectPr><w:pgSz w:w="12240" w:h="15840"/></w:sectPr>'
  expect_equal(fix_section_breaks_xml(single), single)
  expect_equal(count_section_breaks_xml(single), 0L)
})
