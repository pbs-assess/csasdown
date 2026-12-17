#' Read image dimensions from a PNG file header
#' @param path Path to PNG file
#' @return List with width and height, or NULL
#' @keywords internal
#' @noRd
.read_png_dims <- function(path) {
  con <- file(path, "rb")
  on.exit(close(con))
  sig <- readBin(con, "raw", 8L)
  png_sig <- as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a))
  if (!identical(sig, png_sig)) return(NULL)
  readBin(con, "raw", 4L) # chunk length
  readBin(con, "raw", 4L) # "IHDR"
  width <- readBin(con, "integer", 1L, size = 4L, endian = "big")
  height <- readBin(con, "integer", 1L, size = 4L, endian = "big")
  list(width = width, height = height)
}

#' Read image dimensions from a JPEG file header
#' @param path Path to JPEG file
#' @return List with width and height, or NULL
#' @keywords internal
#' @noRd
.read_jpeg_dims <- function(path) {
  con <- file(path, "rb")
  on.exit(close(con))
  sig <- readBin(con, "raw", 2L)
  if (!identical(sig, as.raw(c(0xff, 0xd8)))) return(NULL)
  repeat {
    byte <- readBin(con, "raw", 1L)
    if (length(byte) == 0L) return(NULL)
    if (byte != as.raw(0xff)) next
    marker <- readBin(con, "raw", 1L)
    if (length(marker) == 0L) return(NULL)
    # SOF0 or SOF2 contain dimensions
    if (marker %in% as.raw(c(0xc0, 0xc2))) {
      readBin(con, "raw", 3L) # length (2) + precision (1)
      height <- readBin(con, "integer", 1L, size = 2L, endian = "big", signed = FALSE)
      width <- readBin(con, "integer", 1L, size = 2L, endian = "big", signed = FALSE)
      return(list(width = width, height = height))
    }
    # Skip other marker segments
    if (marker > as.raw(0x00) && marker != as.raw(0xff)) {
      len <- readBin(con, "integer", 1L, size = 2L, endian = "big", signed = FALSE)
      if (length(len) == 0L || is.na(len)) return(NULL)
      readBin(con, "raw", max(0L, len - 2L))
    }
  }
}

#' Get image dimensions
#'
#' Reads width and height from PNG/JPEG files via binary headers.
#' Falls back to magick for other formats.
#'
#' @param path Path to image file
#' @return List with width and height, or NULL if unreadable
#' @keywords internal
#' @noRd
get_image_dimensions <- function(path) {
  ext <- tolower(tools::file_ext(path))
  dims <- switch(ext,
    png = .read_png_dims(path),
    jpg = , jpeg = .read_jpeg_dims(path),
    NULL
  )
  if (!is.null(dims)) return(dims)
  if (requireNamespace("magick", quietly = TRUE)) {
    info <- magick::image_info(magick::image_read(path))
    return(list(width = info$width, height = info$height))
  }
  NULL
}

#' Fix list indentation in numbering XML
#'
#' @description Removes indentation from list level definitions in numbering.xml.
#' This removes the <w:ind> tags from within <w:lvl> elements that cause unwanted
#' list indentation in the rendered document.
#'
#' @param xml_content Character string containing numbering XML content
#' @return Modified XML content as character string
#' @keywords internal
#' @noRd
fix_list_indentation_xml <- function(xml_content) {
  xml_content <- gsub(
    '<w:ind w:left="[0-9]+" w:hanging="[0-9]+"/>',
    '<w:ind w:left="360" w:hanging="360"/>',
    xml_content,
    perl = TRUE
  )

  xml_content
}

#' Fix table caption XML content
#'
#' @description Removes center justification from TableCaption styles and
#' renames them to Caption-Table. This is the core XML transformation.
#'
#' @param xml_content Character string containing XML content
#' @return Modified XML content as character string
#' @keywords internal
#' @noRd
fix_table_caption_xml <- function(xml_content) {
  # Remove center justification from TableCaption styles
  # Do this BEFORE renaming to Caption-Table
  xml_content <- gsub(
    '<w:pStyle w:val="TableCaption"/>\\s*<w:jc w:val="center"/>',
    '<w:pStyle w:val="TableCaption"/>',
    xml_content,
    perl = TRUE
  )

  # Rename TableCaption references to Caption-Table
  xml_content <- gsub(
    '<w:pStyle w:val="TableCaption"/>',
    '<w:pStyle w:val="Caption-Table"/>',
    xml_content,
    fixed = TRUE
  )

  # Preserve paragraph spacing of Table - Caption style
  caption_ppr_pattern <- '<w:pPr>(?:(?!</w:pPr>).)*<w:pStyle w:val="Caption-Table"\\s*/>(?:(?!</w:pPr>).)*</w:pPr>'
  matches <- gregexpr(caption_ppr_pattern, xml_content, perl = TRUE)
  caption_ppr <- regmatches(xml_content, matches)

  if (length(caption_ppr[[1]]) && !identical(caption_ppr[[1]], character(0))) {
    fixed_caption_ppr <- lapply(caption_ppr, function(properties) {
      properties <- gsub('<w:spacing\\b[^>]*/>', '', properties, perl = TRUE)
      gsub('<w:jc w:val="center"/>', '', properties, fixed = TRUE)
    })
    regmatches(xml_content, matches) <- fixed_caption_ppr
  }

  # Fix appendix caption spacing: remove trailing space after "Table A." in <w:t> tags
  # Pattern: <w:t ...>Table A. </w:t> -> <w:t ...>Table A.</w:t>
  xml_content <- gsub(
    '((?:Table|Tableau) [A-Z])\\. </w:t>',
    '\\1.</w:t>',
    xml_content,
    perl = TRUE
  )

  # Fix appendix figure spacing: remove trailing space after "Figure A." in <w:t> tags
  xml_content <- gsub(
    '(Figure [A-Z])\\. </w:t>',
    '\\1.</w:t>',
    xml_content,
    perl = TRUE
  )

  # Fix appendix caption separator spacing: remove extra space in ". " separator
  # The pattern is: after a SEQ field ends, there's a text element with ".  " (period + 2 spaces)
  # We want to change it to ". " (period + single space)
  # Pattern: <w:t ...>.  </w:t> -> <w:t ...>. </w:t>
  xml_content <- gsub(
    '<w:t([^>]*)>\\.  </w:t>',
    '<w:t\\1>. </w:t>',
    xml_content,
    perl = TRUE
  )

  # Fix appendix cross-references
  xml_content <- fix_appendix_crossrefs_xml(xml_content)

  xml_content <- fix_equation_numbers_xml(xml_content)

  # Remove empty paragraphs (moves page breaks into following paragraph)
  # xml_content <- remove_empty_paragraphs_xml(xml_content)

  xml_content
}

#' Use localized figure caption style when available
#'
#' @description Rewrites figure caption style IDs to the localized French style
#' (`LgendeFigure`) when that style exists in the document.
#'
#' @param xml_content Character string containing document.xml content
#' @param styles_content Character string containing styles.xml content
#' @return Modified XML content as character string
#' @keywords internal
#' @noRd
use_localized_figure_caption_style_xml <- function(xml_content, styles_content) {
  if (is.null(styles_content) || !nzchar(styles_content)) {
    return(xml_content)
  }

  # French frontmatter templates use this internal style ID for "Légende : Figure".
  if (!grepl('w:styleId="LgendeFigure"', styles_content, fixed = TRUE)) {
    return(xml_content)
  }

  xml_content <- gsub(
    '<w:pStyle w:val="Caption-?Figure"\\s*/>',
    '<w:pStyle w:val="LgendeFigure"/>',
    xml_content,
    perl = TRUE
  )

  xml_content
}

#' Use localized table caption style when available
#'
#' @description Rewrites standalone table caption style IDs to the localized French
#' style (`LgendeTableau`) when that style exists in the document. This targets
#' table captions and avoids changing table-cell paragraph styles.
#'
#' @param xml_content Character string containing document.xml content
#' @param styles_content Character string containing styles.xml content
#' @return Modified XML content as character string
#' @keywords internal
#' @noRd
use_localized_table_caption_style_xml <- function(xml_content, styles_content) {
  if (is.null(styles_content) || !nzchar(styles_content)) {
    return(xml_content)
  }

  # French frontmatter templates use this internal style ID for "Légende : Tableau".
  if (!grepl('w:styleId="LgendeTableau"', styles_content, fixed = TRUE)) {
    return(xml_content)
  }

  table_caption_style_pattern <- '<w:pStyle w:val="(?:Caption-Table|CaptionTable|TableCaption)"\\s*/>'

  # Primary rule: style appears in a paragraph that has keepNext (table caption).
  xml_content <- gsub(
    paste0(
      table_caption_style_pattern,
      '(?=(?:(?!</w:pPr>).)*<w:keepNext(?:\\s+w:val="[^"]+")?\\s*/>)'
    ),
    '<w:pStyle w:val="LgendeTableau"/>',
    xml_content,
    perl = TRUE
  )

  # Fallback rule: style appears in a paragraph immediately before a table.
  xml_content <- gsub(
    paste0(
      table_caption_style_pattern,
      '(?=(?:(?!</w:p>).)*</w:p>\\s*<w:tbl>)'
    ),
    '<w:pStyle w:val="LgendeTableau"/>',
    xml_content,
    perl = TRUE
  )

  xml_content
}

#' Remove empty paragraphs from Word XML
#'
#' @description Removes paragraph elements that contain no meaningful text content.
#' An empty paragraph is defined as one that has no <w:t> tags with actual text,
#' though it may contain bookmarks, formatting, and other non-text elements.
#'
#' @param xml_content Character string containing XML content
#' @return Modified XML content as character string
#' @keywords internal
#' @noRd
remove_empty_paragraphs_xml <- function(xml_content) {
  # Move page breaks from standalone paragraphs into the following paragraph
  # This removes the extra line while preserving the page break
  # Pattern: <w:p><w:r><w:br w:type="page"/></w:r></w:p> followed by anything then <w:p>
  # The "anything" can include bookmarks, section breaks, etc.
  # Replace with: <w:p><w:r><w:br w:type="page"/></w:r> (merge into next paragraph)

  xml_content <- gsub(
    '(<w:p>)\\s*<w:r>\\s*<w:br w:type="page"/>\\s*</w:r>\\s*</w:p>((?:(?!<w:p>).)*?)(<w:p>)',
    '\\2\\3<w:r><w:br w:type="page"/></w:r>',
    xml_content,
    perl = TRUE
  )

  # Also remove truly empty paragraphs (just in case)
  # Pattern 1: <w:p><w:pPr/></w:p> (self-closing pPr)
  xml_content <- gsub('<w:p><w:pPr/></w:p>', '', xml_content, fixed = TRUE)

  # Pattern 2: <w:p><w:pPr></w:pPr></w:p> (empty pPr)
  xml_content <- gsub('<w:p><w:pPr></w:pPr></w:p>', '', xml_content, fixed = TRUE)

  xml_content
}

#' Fix table cell paragraph styles
#'
#' @description Replaces Normal style with BodyText style in table cell content.
#' The officedown mapstyles parameter should handle this, but it doesn't apply
#' to table cell content, only to regular paragraphs.
#'
#' @param xml_content Character string containing XML content
#' @return Modified XML content as character string
#' @keywords internal
#' @noRd
fix_table_cell_styles_xml <- function(xml_content) {
  # Inject appropriate styles into table cell paragraphs:
  # - First row (header): Caption-Table (font size removed to use style default)
  # - Other rows (body): BodyText (keep 10pt font size)

  # Step 1: Remove duplicate styles (function may be called multiple times)
  xml_content <- gsub(
    '<w:pPr>(?:<w:pStyle w:val="(?:BodyText|Caption-Table)"/>)+',
    '<w:pPr>',
    xml_content,
    perl = TRUE
  )

  # Step 2: Process each table individually to track row positions
  # Use regmatches replacement to avoid repeatedly rescanning large strings.
  table_pattern <- '<w:tbl[^>]*>.*?</w:tbl>'
  tables <- gregexpr(table_pattern, xml_content, perl = TRUE)

  if (tables[[1]][1] == -1) {
    return(xml_content)
  }

  table_matches <- regmatches(xml_content, tables)[[1]]

  for (table_idx in seq_along(table_matches)) {
    modified_table <- table_matches[table_idx]

    # Remove Helvetica font specifications from all table cells.
    # Let the Word styles (Caption-Table or BodyText) control the font.
    modified_table <- gsub(
      '<w:rFonts w:ascii="Helvetica" w:hAnsi="Helvetica" w:eastAsia="Helvetica" w:cs="Helvetica"/>',
      '<w:rFonts/>',
      modified_table,
      fixed = TRUE
    )

    row_pattern <- '<w:tr[^>]*>.*?</w:tr>'
    rows <- gregexpr(row_pattern, modified_table, perl = TRUE)
    if (rows[[1]][1] == -1) {
      table_matches[table_idx] <- modified_table
      next
    }

    row_matches <- regmatches(modified_table, rows)[[1]]

    for (row_idx in seq_along(row_matches)) {
      is_header <- row_idx == 1
      style_name <- if (is_header) "Caption-Table" else "BodyText"

      row_matches[row_idx] <- gsub(
        '(</w:tcPr>\\s*<w:p>\\s*<w:pPr>)(?!\\s*<w:pStyle)',
        paste0('\\1<w:pStyle w:val="', style_name, '"/>'),
        row_matches[row_idx],
        perl = TRUE
      )

      # Let Caption-Table style control header text size.
      if (is_header) {
        row_matches[row_idx] <- gsub('<w:sz w:val="20"/>', '', row_matches[row_idx], fixed = TRUE)
        row_matches[row_idx] <- gsub('<w:szCs w:val="20"/>', '', row_matches[row_idx], fixed = TRUE)
      }
    }

    regmatches(modified_table, rows) <- list(row_matches)
    table_matches[table_idx] <- modified_table
  }

  regmatches(xml_content, tables) <- list(table_matches)

  xml_content
}

#' Fix appendix cross-references in Word XML
#'
#' @description Modifies REF fields that point to appendix figures/tables to display
#' the correct appendix-prefixed numbers (e.g., "A.1" instead of just "1"). Bookdown
#' generates cross-references using Word REF fields, but these only capture the
#' sequential number, not the "Figure A." prefix. This function adds a format switch
#' to include the prefix.
#'
#' @param xml_content Character string containing XML content
#' @return Modified XML content as character string
#' @keywords internal
#' @noRd
fix_appendix_crossrefs_xml <- function(xml_content) {
  # Strategy:
  # 1. Find all figure/table captions with appendix numbering (e.g., "Figure A.")
  # 2. Build a mapping: bookmark name -> appendix prefix (e.g., "app-fig1" -> "A.")
  # 3. Find REF fields pointing to those bookmarks
  # 4. Add Word format switch \# "A.0" to display prefix + number

  bookmark_prefixes <- list()

  # Find figure captions with appendix prefixes
  # Pattern: "Figure A." in a text run, followed by a bookmark
  # More lenient pattern that doesn't require SEQ field (which might be far away)
  fig_caption_pattern <- '<w:t[^>]*>Figure ([A-Z])\\.</w:t>[^<]*</w:r>\\s*<w:bookmarkStart[^>]+w:name="([^"]+)"'

  fig_matches <- gregexpr(fig_caption_pattern, xml_content, perl = TRUE)
  if (fig_matches[[1]][1] != -1) {
    # Use regmatches with capture=TRUE to get captured groups
    match_list <- regmatches(xml_content, fig_matches, invert = FALSE)
    # Extract capture groups manually by re-matching each full match
    for (full_match in match_list[[1]]) {
      # Extract the letter (first capture group)
      letter_match <- regexpr('>Figure ([A-Z])\\.', full_match, perl = TRUE)
      letter_start <- attr(letter_match, "capture.start")[1]
      letter_length <- attr(letter_match, "capture.length")[1]
      appendix_letter <- substr(full_match, letter_start, letter_start + letter_length - 1)

      # Extract the bookmark name (second capture group)
      bookmark_match <- regexpr('w:name="([^"]+)"', full_match, perl = TRUE)
      bookmark_start <- attr(bookmark_match, "capture.start")[1]
      bookmark_length <- attr(bookmark_match, "capture.length")[1]
      bookmark_name <- substr(full_match, bookmark_start, bookmark_start + bookmark_length - 1)

      bookmark_prefixes[[bookmark_name]] <- paste0(appendix_letter, ".")
    }
  }

  # Find table captions with appendix prefixes
  tab_caption_pattern <- '<w:t[^>]*>(?:Table|Tableau) ([A-Z])\\.</w:t>[^<]*</w:r>\\s*<w:bookmarkStart[^>]+w:name="([^"]+)"'

  tab_matches <- gregexpr(tab_caption_pattern, xml_content, perl = TRUE)
  if (tab_matches[[1]][1] != -1) {
    match_list <- regmatches(xml_content, tab_matches, invert = FALSE)
    for (full_match in match_list[[1]]) {
      # Extract the letter
      letter_match <- regexpr('>(?:Table|Tableau) ([A-Z])\\.', full_match, perl = TRUE)
      letter_start <- attr(letter_match, "capture.start")[1]
      letter_length <- attr(letter_match, "capture.length")[1]
      appendix_letter <- substr(full_match, letter_start, letter_start + letter_length - 1)

      # Extract the bookmark name
      bookmark_match <- regexpr('w:name="([^"]+)"', full_match, perl = TRUE)
      bookmark_start <- attr(bookmark_match, "capture.start")[1]
      bookmark_length <- attr(bookmark_match, "capture.length")[1]
      bookmark_name <- substr(full_match, bookmark_start, bookmark_start + bookmark_length - 1)

      bookmark_prefixes[[bookmark_name]] <- paste0(appendix_letter, ".")
    }
  }

  # Build a mapping of bookmarks to their actual caption numbers
  # Strategy: For each bookmark with an appendix prefix, find the SEQ field that follows it
  # and determine what number it represents by counting preceding SEQ fields of the same type
  bookmark_numbers <- list()

  for (bookmark_name in names(bookmark_prefixes)) {
    prefix <- bookmark_prefixes[[bookmark_name]]
    letter <- sub('\\.$', '', prefix)  # e.g., "A." -> "A"

    # Determine if this is a figure or table
    seq_type <- if (grepl('^(fig-|app.*fig)', bookmark_name)) "fig" else "tab"

    # Find the bookmark position
    bookmark_pattern <- sprintf('<w:bookmarkStart[^>]+w:name="%s"', bookmark_name)
    bookmark_match <- regexpr(bookmark_pattern, xml_content, perl = TRUE)

    if (bookmark_match > 0) {
      # Extract text from bookmark onward to find the following SEQ field
      text_after_bookmark <- substr(xml_content, bookmark_match, nchar(xml_content))

      # Find the first SEQ field for this type after the bookmark
      # Pattern: SEQ fig:A or SEQ tab:A (the sequence type specific to this appendix)
      seq_pattern_after <- sprintf('SEQ %s:%s', seq_type, letter)
      seq_match_after <- regexpr(seq_pattern_after, text_after_bookmark, fixed = TRUE)

      if (seq_match_after > 0) {
        # Now count how many SEQ fields of this type appear in the document
        # up to and including this one
        seq_position_in_doc <- bookmark_match + seq_match_after - 1

        # Count all SEQ fields of this specific type up to this position
        text_up_to_seq <- substr(xml_content, 1, seq_position_in_doc + nchar(seq_pattern_after))
        all_seq_matches <- gregexpr(seq_pattern_after, text_up_to_seq, fixed = TRUE)
        seq_number <- length(regmatches(text_up_to_seq, all_seq_matches)[[1]])

        if (seq_number > 0) {
          bookmark_numbers[[bookmark_name]] <- paste0(prefix, seq_number)
        }
      }
    }
  }

  # Fix REF fields by replacing them with the actual text
  # Instead of modifying the field code, replace the entire hyperlink structure
  # with plain text showing the correct number
  for (bookmark in names(bookmark_numbers)) {
    number_text <- bookmark_numbers[[bookmark]]

    # Find and replace the entire hyperlink structure that contains the REF field
    # Pattern: <w:hyperlink w:anchor="bookmark">...<w:instrText>REF bookmark \h</w:instrText>...</w:hyperlink>
    # Replace with: <w:r><w:t>A.1</w:t></w:r>

    # Use (?s) flag to enable DOTALL mode so . matches newlines
    hyperlink_pattern <- sprintf(
      '(?s)<w:hyperlink w:anchor="%s">.*?</w:hyperlink>',
      bookmark
    )

    replacement <- sprintf(
      '<w:r><w:t>%s</w:t></w:r>',
      number_text
    )

    xml_content <- gsub(hyperlink_pattern, replacement, xml_content, perl = TRUE)
  }

  # Fix appendix section cross-references (e.g., "Appendix 3" -> "Appendix A")
  xml_content <- fix_appendix_section_refs_xml(xml_content)

  xml_content
}

#' Fix appendix section cross-references in Word XML
#'
#' @description Replaces chapter numbers with appendix letters in cross-references
#' to appendix sections (e.g., "Appendix 3" becomes "Appendix A"). Bookdown treats
#' appendices as regular chapters, so \@ref(app:biology) resolves to a chapter
#' number rather than a letter. This function identifies which chapters are
#' appendices and replaces their numbers with the corresponding letters.
#'
#' @param xml_content Character string containing XML content
#' @return Modified XML content as character string
#' @keywords internal
#' @noRd
fix_appendix_section_refs_xml <- function(xml_content) {
  # Strategy:
  # 1. Find appendix headings with bookmarks (e.g., app:biology) and their letters
  # 2. Find cross-references to those bookmarks that appear as "Appendix <number>"
  # 3. Replace the number with the corresponding letter

  # Build a mapping from bookmark names to appendix letters
  # Pattern: Find bookmarks like app:biology that are near "APPENDIX A." text
  bookmark_to_letter <- list()
  appendix_heading_pattern <- '<w:t[^>]*>APPENDIX ([A-Z])(?=\\.|\\s|</w:t>)'

  # Find all appendix bookmarks (bookmarks that start with "app:")
  bookmark_pattern <- '<w:bookmarkStart[^>]+w:name="(app:[^"]+)"'
  bookmark_matches <- gregexpr(bookmark_pattern, xml_content, perl = TRUE)

  if (bookmark_matches[[1]][1] != -1) {
    match_starts <- bookmark_matches[[1]]

    for (i in seq_along(match_starts)) {
      pos <- match_starts[i]

      # Extract the full match to get the bookmark name
      match_len <- attr(bookmark_matches[[1]], "match.length")[i]
      full_match <- substr(xml_content, pos, pos + match_len - 1)

      # Extract bookmark name using capture group
      name_match <- regexpr('w:name="(app:[^"]+)"', full_match, perl = TRUE)
      if (name_match > 0) {
        name_start <- attr(name_match, "capture.start")[1]
        name_len <- attr(name_match, "capture.length")[1]
        bookmark_name <- substr(full_match, name_start, name_start + name_len - 1)

        # Look ahead in the document for "APPENDIX [LETTER]." text
        # It should appear within ~500 characters after the bookmark
        text_chunk <- substr(xml_content, pos, min(nchar(xml_content), pos + 500))

        appendix_match <- regexpr(appendix_heading_pattern, text_chunk, perl = TRUE)

        if (appendix_match > 0) {
          # Extract the letter
          letter_start <- attr(appendix_match, "capture.start")[1]
          letter_len <- attr(appendix_match, "capture.length")[1]
          appendix_letter <- substr(text_chunk, letter_start, letter_start + letter_len - 1)

          bookmark_to_letter[[bookmark_name]] <- appendix_letter
        }
      }
    }
  }

  # Now we have a mapping of bookmark names to letters
  # But cross-references in the text don't show the bookmark name - they just show a number
  # We need to figure out which numbers correspond to which appendices

  # The challenge: "Appendix 3" doesn't tell us which bookmark it refers to
  # We need to find patterns and infer the mapping

  # Alternative: Find all "Appendix X" patterns and look at the surrounding context
  # to see if there are any clues (like nearby hyperlinks or REF fields)

  # Actually, let's try a simpler approach:
  # Find appendix headings with their letters and count which chapter number they are
  # But count ONLY numbered chapters (exclude those that might be unnumbered)

  # Better approach: Build chapter-to-letter mapping by looking at actual appendix headings
  # and inferring their sequential position among appendices

  appendix_letters_in_order <- c()

  # Find appendix headings in document order
  appendix_heading_matches <- gregexpr(appendix_heading_pattern, xml_content, perl = TRUE)

  if (appendix_heading_matches[[1]][1] != -1) {
    positions <- appendix_heading_matches[[1]]

    for (i in seq_along(positions)) {
      pos <- positions[i]
      match_len <- attr(appendix_heading_matches[[1]], "match.length")[i]
      full_match <- substr(xml_content, pos, pos + match_len - 1)

      # Extract letter
      letter_match <- regexpr('>APPENDIX ([A-Z])', full_match, perl = TRUE)
      if (letter_match > 0) {
        letter_start <- attr(letter_match, "capture.start")[1]
        letter_len <- attr(letter_match, "capture.length")[1]
        letter <- substr(full_match, letter_start, letter_start + letter_len - 1)

        appendix_letters_in_order <- c(appendix_letters_in_order, letter)
      }
    }
  }

  # Now find all "Appendix X" cross-references and figure out what X values exist
  # Pattern: "Appendix" followed by a space and a number
  # Note: There can be a lot of XML/whitespace between "Appendix" and the number
  # Use (?s) to make . match newlines (DOTALL mode)
  ref_pattern <- '(?s)Appendix</w:t>.*?<w:t[^>]*>(\\d+)</w:t>'
  ref_matches <- gregexpr(ref_pattern, xml_content, perl = TRUE)

  chapter_numbers_found <- c()

  if (ref_matches[[1]][1] != -1) {
    for (i in seq_along(ref_matches[[1]])) {
      pos <- ref_matches[[1]][i]
      match_len <- attr(ref_matches[[1]], "match.length")[i]
      full_match <- substr(xml_content, pos, pos + match_len - 1)

      # Extract the number
      num_match <- regexpr('<w:t[^>]*>(\\d+)</w:t>', full_match, perl = TRUE)
      if (num_match > 0) {
        num_start <- attr(num_match, "capture.start")[1]
        num_len <- attr(num_match, "capture.length")[1]
        chapter_num <- substr(full_match, num_start, num_start + num_len - 1)

        if (!(chapter_num %in% chapter_numbers_found)) {
          chapter_numbers_found <- c(chapter_numbers_found, chapter_num)
        }
      }
    }
  }

  # Sort the chapter numbers and map them to letters in order
  chapter_numbers_found <- sort(as.numeric(chapter_numbers_found))
  chapter_to_letter <- list()

  for (i in seq_along(chapter_numbers_found)) {
    if (i <= length(appendix_letters_in_order)) {
      chapter_num <- as.character(chapter_numbers_found[i])
      chapter_to_letter[[chapter_num]] <- appendix_letters_in_order[i]
    }
  }

  # Now replace "Appendix X" with "Appendix LETTER"
  for (chapter_num in names(chapter_to_letter)) {
    letter <- chapter_to_letter[[chapter_num]]

    # Pattern: Appendix</w:t> ... <w:t>CHAPTER_NUM</w:t>
    # Use (?s) to make . match newlines in DOTALL mode
    # The (?:(?!</w:p>).) construct ensures we don't cross paragraph boundaries
    # even with DOTALL mode enabled
    pattern <- sprintf(
      '(?s)(Appendix</w:t>)((?:(?!</w:p>).)*?)(<w:t[^>]*>)%s(</w:t>)',
      chapter_num
    )

    replacement <- sprintf(
      '\\1\\2\\3%s\\4',
      letter
    )

    xml_content <- gsub(pattern, replacement, xml_content, perl = TRUE)
  }

  xml_content
}

#' Apply Abstract Heading style to ABSTRACT section in XML
#'
#' @description Replaces Heading1 style with Abstract Heading style for
#' paragraphs containing "ABSTRACT" or "R\u00c9SUM\u00c9" text.
#'
#' @param xml_content Character string containing XML content
#' @return Modified XML content as character string
#' @keywords internal
#' @noRd
apply_abstract_heading_style_xml <- function(xml_content) {
  # More flexible pattern that handles various XML structures
  # Matches: <w:pPr>...<w:pStyle w:val="Heading1"/>...</w:pPr><w:r...>...<w:t>ABSTRACT</w:t>
  pattern <- paste0(
    '(<w:pPr[^>]*>(?:(?!</w:pPr>).)*)',
    '<w:pStyle w:val="Heading1"/>',
    '((?:(?!</w:pPr>).)*</w:pPr>\\s*<w:r[^>]*>(?:(?!</w:r>).)*<w:t[^>]*>)',
    'ABSTRACT',
    '(</w:t>)'
  )

  replacement <- paste0(
    '\\1',
    '<w:pStyle w:val="Abstract Heading"/>',
    '\\2',
    'ABSTRACT',
    '\\3'
  )

  xml_content <- gsub(pattern, replacement, xml_content, perl = TRUE)

  # French version
  pattern_fr <- paste0(
    '(<w:pPr[^>]*>(?:(?!</w:pPr>).)*)',
    '<w:pStyle w:val="Heading1"/>',
    '((?:(?!</w:pPr>).)*</w:pPr>\\s*<w:r[^>]*>(?:(?!</w:r>).)*<w:t[^>]*>)',
    'R\u00c9SUM\u00c9',
    '(</w:t>)'
  )

  replacement_fr <- paste0(
    '\\1',
    '<w:pStyle w:val="Abstract Heading"/>',
    '\\2',
    'R\u00c9SUM\u00c9',
    '\\3'
  )

  xml_content <- gsub(pattern_fr, replacement_fr, xml_content, perl = TRUE)

  xml_content
}

#' Extract style definitions from reference template
#'
#' @param ref_docx_path Path to reference .docx file
#' @param style_ids Character vector of style IDs to extract
#' @return Named list of style definitions (XML strings)
#' @keywords internal
#' @noRd
extract_styles_from_reference <- function(ref_docx_path, style_ids = c("TableCaption", "Caption-Table")) {
  ref_temp <- tempfile()
  dir.create(ref_temp)
  on.exit(unlink(ref_temp, recursive = TRUE), add = TRUE)

  utils::unzip(ref_docx_path, exdir = ref_temp)

  ref_styles_path <- file.path(ref_temp, "word", "styles.xml")
  if (!file.exists(ref_styles_path)) {
    return(list())
  }

  ref_styles <- readLines(ref_styles_path, warn = FALSE)
  ref_styles <- paste(ref_styles, collapse = "\n")

  styles <- list()
  for (style_id in style_ids) {
    pattern <- sprintf(
      '<w:style[^>]*w:styleId="%s"[^>]*>.*?</w:style>',
      style_id
    )
    style_def <- regmatches(ref_styles, regexpr(pattern, ref_styles, perl = TRUE))
    if (length(style_def) > 0) {
      styles[[style_id]] <- style_def
    }
  }

  styles
}

#' Inject style definitions into styles.xml
#'
#' @param styles_xml_path Path to styles.xml file
#' @param style_definitions Named list of style definitions (XML strings)
#' @param replace_existing Logical, whether to replace existing styles with same ID
#' @keywords internal
#' @noRd
inject_styles_into_styles_xml <- function(styles_xml_path, style_definitions, replace_existing = TRUE) {
  if (!file.exists(styles_xml_path) || length(style_definitions) == 0) {
    return(invisible(NULL))
  }

  styles_content <- readLines(styles_xml_path, warn = FALSE)
  styles_content <- paste(styles_content, collapse = "\n")

  # Remove existing styles if requested
  if (replace_existing) {
    for (style_id in names(style_definitions)) {
      pattern <- sprintf(
        '<w:style[^>]*w:styleId="%s"[^>]*>.*?</w:style>',
        style_id
      )
      styles_content <- gsub(pattern, '', styles_content, perl = TRUE)
    }
  }

  # Insert all styles before </w:styles>
  styles_to_add <- paste0(
    paste(unlist(style_definitions), collapse = "\n"),
    "\n</w:styles>"
  )

  styles_content <- sub(
    '</w:styles>',
    styles_to_add,
    styles_content,
    fixed = TRUE
  )

  writeLines(styles_content, styles_xml_path)
  invisible(NULL)
}

#' Process document.xml with table fixes
#'
#' @param doc_xml_path Path to document.xml file
#' @param styles_xml_path Optional path to styles.xml file
#' @keywords internal
#' @noRd
process_document_xml <- function(doc_xml_path, styles_xml_path = NULL) {
  if (!file.exists(doc_xml_path)) {
    return(invisible(NULL))
  }

  xml_content <- readLines(doc_xml_path, warn = FALSE)
  xml_content <- paste(xml_content, collapse = "")

  styles_content <- NULL
  if (!is.null(styles_xml_path) && file.exists(styles_xml_path)) {
    styles_content <- readLines(styles_xml_path, warn = FALSE)
    styles_content <- paste(styles_content, collapse = "")
  }

  xml_content <- fix_table_caption_xml(xml_content)
  xml_content <- use_localized_figure_caption_style_xml(xml_content, styles_content)
  xml_content <- use_localized_table_caption_style_xml(xml_content, styles_content)
  xml_content <- fix_table_cell_styles_xml(xml_content)
  writeLines(xml_content, doc_xml_path)

  invisible(NULL)
}

#' Copy table caption styles from reference template to document
#'
#' @param temp_dir Directory where .docx has been extracted
#' @param ref_docx_path Path to reference .docx template
#' @keywords internal
#' @noRd
copy_styles_to_docx <- function(temp_dir, ref_docx_path) {
  styles_xml_path <- file.path(temp_dir, "word", "styles.xml")
  if (!file.exists(styles_xml_path)) {
    return(invisible(NULL))
  }

  # Extract caption styles from reference
  style_definitions <- extract_styles_from_reference(
    ref_docx_path,
    style_ids = c("TableCaption", "Caption-Table", "Caption-Figure")
  )

  # Inject them into the document's styles.xml
  inject_styles_into_styles_xml(
    styles_xml_path,
    style_definitions,
    replace_existing = TRUE
  )

  invisible(NULL)
}

#' Process embedded .docx files within a parent .docx
#'
#' @param parent_temp_dir Directory where parent .docx has been extracted
#' @param ref_docx_path Path to reference .docx template
#' @keywords internal
#' @noRd
process_embedded_docx_files <- function(parent_temp_dir, ref_docx_path) {
  embedded_docx <- list.files(
    file.path(parent_temp_dir, "word"),
    pattern = "\\.docx$",
    full.names = TRUE
  )

  for (embedded_file in embedded_docx) {
    # Create temp dir for this embedded file
    embedded_temp <- tempfile()
    dir.create(embedded_temp)
    on.exit(unlink(embedded_temp, recursive = TRUE), add = TRUE)

    # Extract embedded .docx
    utils::unzip(embedded_file, exdir = embedded_temp)

    # Process its document.xml
    embedded_doc_xml <- file.path(embedded_temp, "word", "document.xml")
    embedded_styles_xml <- file.path(embedded_temp, "word", "styles.xml")
    process_document_xml(embedded_doc_xml, styles_xml_path = embedded_styles_xml)

    # Copy styles to embedded document
    copy_styles_to_docx(embedded_temp, ref_docx_path)

    # Process numbering.xml in embedded document
    embedded_numbering_xml <- file.path(embedded_temp, "word", "numbering.xml")
    if (file.exists(embedded_numbering_xml)) {
      numbering_content <- readLines(embedded_numbering_xml, warn = FALSE)
      numbering_content <- paste(numbering_content, collapse = "")
      numbering_content <- fix_list_indentation_xml(numbering_content)
      writeLines(numbering_content, embedded_numbering_xml)
    }

    # Re-zip the embedded .docx
    curr_dir <- getwd()
    setwd(embedded_temp)
    unlink(embedded_file)
    files_to_zip <- list.files(recursive = TRUE, all.files = TRUE, include.dirs = FALSE)
    zip::zip(embedded_file, files_to_zip, mode = "mirror", include_directories = FALSE)
    setwd(curr_dir)
  }

  invisible(NULL)
}

#' Fix table caption alignment in Word document
#'
#' @description Removes center justification override from table captions when
#' ft.align="center" is used. This is a workaround for an officedown issue where
#' ft.align applies to both the table and its caption.
#'
#' @param docx_file Path to the .docx file to fix
#' @param reference_docx Path to reference .docx template to copy styles from.
#'   If NULL, will try to detect based on context. Can be either a full path
#'   or just the filename (will look in inst/csas-docx/).
#' @keywords internal
#' @noRd
fix_table_caption_alignment <- function(docx_file, reference_docx = NULL) {
  # Determine reference template if not provided
  if (is.null(reference_docx)) {
    # Default to resdoc template
    reference_docx <- "resdoc-content.docx"
  }

  # If only filename provided, get full path from inst/csas-docx/
  if (!file.exists(reference_docx)) {
    reference_docx <- system.file(
      "csas-docx",
      reference_docx,
      package = "csasdown"
    )
  }

  if (!file.exists(reference_docx)) {
    warning("Reference template not found: ", reference_docx)
    return(invisible(docx_file))
  }

  # Create temporary directory for extraction
  temp_dir <- tempfile()
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  # Extract the .docx (which is a zip file)
  utils::unzip(docx_file, exdir = temp_dir)

  # Process main document.xml
  doc_xml_path <- file.path(temp_dir, "word", "document.xml")
  styles_xml_path <- file.path(temp_dir, "word", "styles.xml")
  process_document_xml(doc_xml_path, styles_xml_path = styles_xml_path)

  # Copy styles from reference template to main document
  copy_styles_to_docx(temp_dir, reference_docx)

  # Process numbering.xml to remove list indentation
  numbering_xml_path <- file.path(temp_dir, "word", "numbering.xml")
  if (file.exists(numbering_xml_path)) {
    numbering_content <- readLines(numbering_xml_path, warn = FALSE)
    numbering_content <- paste(numbering_content, collapse = "")
    numbering_content <- fix_list_indentation_xml(numbering_content)
    writeLines(numbering_content, numbering_xml_path)
  }

  # Process embedded .docx files (for resdoc with tmp-content.docx, etc.)
  process_embedded_docx_files(temp_dir, reference_docx)

  # Re-zip the modified files back to .docx
  curr_dir <- getwd()
  setwd(temp_dir)

  # Create new zip with all files in a temp location
  temp_zip <- tempfile(fileext = ".zip")
  files_to_zip <- list.files(recursive = TRUE, all.files = TRUE, include.dirs = FALSE)
  zip::zip(temp_zip, files_to_zip, mode = "mirror", include_directories = FALSE)

  setwd(curr_dir)

  # Only replace the original once the re-zip has succeeded, otherwise a zip
  # failure would leave no output file at all.
  if (!file.exists(temp_zip)) {
    cli::cli_abort("Failed to re-zip {.file {docx_file}}.")
  }
  unlink(docx_file)
  file.copy(temp_zip, docx_file, overwrite = TRUE)
  unlink(temp_zip)

  invisible(docx_file)
}

#' Add table caption fix post-processor to output format
#'
#' @description Wraps an officedown output format with a post-processor that
#' fixes table caption alignment issues. This eliminates code duplication
#' between different document types.
#'
#' @param base_format An officedown-based output format (e.g., from rdocx_document())
#' @param reference_docx Path or filename of reference .docx template
#' @return The modified output format with post-processor added
#' @keywords internal
#' @noRd
add_caption_fix_postprocessor <- function(base_format, reference_docx) {
  base_post_processor <- base_format$post_processor

  base_format$post_processor <- function(metadata, input_file, output_file, clean, verbose) {
    # Call the original post-processor first
    if (!is.null(base_post_processor)) {
      output_file <- base_post_processor(metadata, input_file, output_file, clean, verbose)
    }

    # Fix table caption centering issue
    fix_table_caption_alignment(output_file, reference_docx = reference_docx)
    edit_document_xml(output_file, fix_section_breaks_xml)

    output_file
  }

  base_format
}

#' Set page numbering format and start value for a document section
#'
#' @param docx_path Path to .docx file
#' @param format Page numbering format: "lowerRoman", "decimal", etc. NULL to use default
#' @param start Starting page number (integer)
#' @param section_index Which section to modify (-1 = last section, 1 = first)
#' @keywords internal
#' @noRd
set_section_page_numbering <- function(docx_path, format = NULL, start = 1, section_index = -1) {
  temp_dir <- tempfile()
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  utils::unzip(docx_path, exdir = temp_dir)

  doc_xml_path <- file.path(temp_dir, "word", "document.xml")
  doc_lines <- readLines(doc_xml_path, warn = FALSE)
  doc_content <- paste(doc_lines, collapse = "\n")

  # (?s) enables DOTALL mode so . matches newlines
  sectpr_pattern <- '(?s)<w:sectPr[^>]*>.*?</w:sectPr>'
  sections <- gregexpr(sectpr_pattern, doc_content, perl = TRUE)

  if (sections[[1]][1] == -1) {
    warning("No section properties found in document")
    return(invisible(docx_path))
  }

  num_sections <- length(sections[[1]])
  target_index <- if (section_index == -1) num_sections else section_index

  if (target_index < 1 || target_index > num_sections) {
    warning(sprintf("Section index %d out of range (1-%d)", target_index, num_sections))
    return(invisible(docx_path))
  }

  match_starts <- sections[[1]]
  match_lengths <- attr(sections[[1]], "match.length")
  target_start <- match_starts[target_index]
  target_length <- match_lengths[target_index]
  target_section <- substr(doc_content, target_start, target_start + target_length - 1)

  target_section_modified <- gsub('<w:pgNumType[^>]*/?>', '', target_section, perl = TRUE)

  pgnum_attrs <- c(
    if (!is.null(format)) sprintf('w:fmt="%s"', format),
    if (!is.null(start)) sprintf('w:start="%d"', as.integer(start))
  )
  pgnum_tag <- sprintf("<w:pgNumType %s/>", paste(pgnum_attrs, collapse = " "))

  target_section_modified <- if (grepl("<w:cols", target_section_modified, fixed = TRUE)) {
    sub("<w:cols", paste0(pgnum_tag, "<w:cols"), target_section_modified, fixed = TRUE)
  } else {
    sub("</w:sectPr>", paste0(pgnum_tag, "</w:sectPr>"), target_section_modified, fixed = TRUE)
  }

  escaped_pattern <- gsub("([\\[\\](){}^$.|*+?\\\\])", "\\\\\\1", target_section, perl = TRUE)
  doc_content <- gsub(escaped_pattern, target_section_modified, doc_content, perl = TRUE)

  writeLines(doc_content, doc_xml_path)

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)

  setwd(temp_dir)
  files <- list.files(recursive = TRUE, full.names = FALSE, include.dirs = FALSE, all.files = TRUE, no.. = TRUE)
  zip::zip(zipfile = file.path(old_wd, docx_path), files = files, mode = "mirror", include_directories = FALSE)

  invisible(docx_path)
}

#' Apply a function to the document.xml of a .docx
#' @keywords internal
#' @noRd
edit_document_xml <- function(docx_path, fn) {
  dir <- tempfile()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::unzip(docx_path, exdir = dir)
  path <- file.path(dir, "word", "document.xml")
  xml <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  writeLines(fn(xml), path, useBytes = TRUE)
  zip_docx_dir(dir, docx_path)
}

#' Count the section breaks before the final section in document.xml
#' @keywords internal
#' @noRd
count_section_breaks_xml <- function(xml_content) {
  max(lengths(regmatches(xml_content, gregexpr("<w:sectPr\\b", xml_content, perl = TRUE))) - 1L, 0L)
}

#' Normalize section breaks within the body (e.g., from officedown's
#' landscape macros) to the page size and margins of the final section
#'
#' @param refs `"final"` gives each break the final section's header/footer
#'   references; `"none"` drops them so each section inherits from the one
#'   before (needed when the document is embedded with `body_add_docx()`).
#' @param restart_numbering Restart arabic page numbers at the first section.
#' @keywords internal
#' @noRd
fix_section_breaks_xml <- function(xml_content, refs = c("final", "none"),
                                   restart_numbering = FALSE) {
  refs <- match.arg(refs)
  m <- gregexpr("(?s)<w:sectPr\\b[^>]*>.*?</w:sectPr>", xml_content, perl = TRUE)
  sects <- regmatches(xml_content, m)[[1]]
  n <- length(sects)
  if (n < 2) return(xml_content)

  final <- sects[n]
  first_match <- function(x, pattern) paste(regmatches(x, regexpr(pattern, x, perl = TRUE)), collapse = "")
  pgsz_attr <- function(x, a) {
    regmatches(x, regexec(sprintf('<w:pgSz\\b[^>]*\\bw:%s="([^"]*)"', a), x))[[1]][2]
  }
  dims <- as.integer(c(pgsz_attr(final, "w"), pgsz_attr(final, "h")))
  pgmar <- first_match(final, "<w:pgMar\\b[^>]*/>")
  final_refs <- if (refs == "final") {
    paste(regmatches(final, gregexpr("<w:(header|footer)Reference\\b[^>]*/>", final))[[1]], collapse = "")
  } else {
    ""
  }

  sects[-n] <- vapply(seq_len(n - 1), function(i) {
    s <- sects[i]
    pgsz <- if (identical(pgsz_attr(s, "orient"), "landscape")) {
      sprintf('<w:pgSz w:w="%d" w:h="%d" w:orient="landscape"/>', max(dims), min(dims))
    } else {
      sprintf('<w:pgSz w:w="%d" w:h="%d"/>', min(dims), max(dims))
    }
    pgnum <- if (!restart_numbering) {
      first_match(s, "<w:pgNumType\\b[^>]*/>")
    } else if (i == 1) {
      '<w:pgNumType w:fmt="decimal" w:start="1"/>'
    } else {
      '<w:pgNumType w:fmt="decimal"/>'
    }
    paste0(
      "<w:sectPr>", final_refs, '<w:type w:val="nextPage"/>', pgsz, pgmar, pgnum,
      first_match(s, "<w:cols\\b[^>]*/>"), "</w:sectPr>"
    )
  }, character(1))
  regmatches(xml_content, m) <- list(sects)
  xml_content
}

#' Prepare section breaks in content that will be embedded with
#' `body_add_docx()`, restarting page numbers at its first section
#'
#' @return The number of section breaks in the content.
#' @keywords internal
#' @noRd
prepare_embedded_sections <- function(docx_path) {
  n <- 0L
  edit_document_xml(docx_path, function(xml) {
    n <<- count_section_breaks_xml(xml)
    fix_section_breaks_xml(xml, refs = "none", restart_numbering = TRUE)
  })
  n
}

#' Insert a section break after the abstract section
#'
#' @param docx_path Path to .docx file
#' @param french Logical, is this a French document?
#' @keywords internal
#' @noRd
insert_section_break_after_abstract <- function(docx_path, french = FALSE) {
  temp_dir <- tempfile()
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  utils::unzip(docx_path, exdir = temp_dir)

  doc_xml_path <- file.path(temp_dir, "word", "document.xml")
  doc_lines <- readLines(doc_xml_path, warn = FALSE)
  doc_content <- paste(doc_lines, collapse = "\n")

  # First, find the abstract heading
  abstract_keyword <- if (french) "R\u00c9SUM\u00c9" else "ABSTRACT"
  abstract_pattern <- paste0('(?s)<w:p>.*?<w:t[^>]*>', abstract_keyword, '</w:t>.*?</w:p>')
  abstract_match <- regexpr(abstract_pattern, doc_content, perl = TRUE)

  if (abstract_match[1] == -1) {
    warning("Could not find abstract heading")
    return(invisible(docx_path))
  }

  # Now find the first Heading1 AFTER the abstract
  # Find ALL Heading1 paragraphs in the document
  # Use negative lookahead to prevent matching across paragraph boundaries
  heading1_pattern <- '(?s)<w:p[^>]*>(?:(?!</w:p>).)*?<w:pPr>(?:(?!</w:p>).)*?<w:pStyle w:val="Heading1[^"]*"(?:(?!</w:p>).)*?</w:pPr>(?:(?!</w:p>).)*?</w:p>'
  all_h1_matches <- gregexpr(heading1_pattern, doc_content, perl = TRUE)

  if (all_h1_matches[[1]][1] == -1) {
    warning("Could not find any Heading1 paragraphs")
    return(invisible(docx_path))
  }

  # Find the first Heading1 that comes AFTER the abstract
  abstract_end_pos <- abstract_match[1] + attr(abstract_match, "match.length")
  h1_positions <- all_h1_matches[[1]]

  intro_match_absolute <- NA
  for (h1_pos in h1_positions) {
    if (h1_pos > abstract_end_pos) {
      intro_match_absolute <- h1_pos
      break
    }
  }

  if (is.na(intro_match_absolute)) {
    warning("Could not find Heading1 after abstract")
    return(invisible(docx_path))
  }

  # Find the last section's footer reference to reuse
  sectpr_pattern <- '(?s)<w:sectPr[^>]*>.*?</w:sectPr>'
  sections <- gregexpr(sectpr_pattern, doc_content, perl = TRUE)

  footer_ref <- ""
  if (sections[[1]][1] != -1) {
    num_sections <- length(sections[[1]])
    match_starts <- sections[[1]]
    match_lengths <- attr(sections[[1]], "match.length")
    last_start <- match_starts[num_sections]
    last_length <- match_lengths[num_sections]
    last_section <- substr(doc_content, last_start, last_start + last_length - 1)

    # Extract footer reference from last section
    footer_match <- regexpr('<w:footerReference w:type="default"[^>]*/>', last_section, perl = TRUE)
    if (footer_match[1] != -1) {
      footer_ref <- paste0('\n      ', substr(last_section, footer_match[1], footer_match[1] + attr(footer_match, "match.length") - 1))
    }
  }

  # Insert a section break with roman numbering and footer reference before the first heading
  section_break <- paste0(
    '<w:p>\n',
    '  <w:pPr>\n',
    '    <w:sectPr>',
    footer_ref, '\n',
    '      <w:pgNumType w:fmt="lowerRoman" w:start="3"/>\n',
    '      <w:pgSz w:w="12240" w:h="15840"/>\n',
    '      <w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440" w:header="720" w:footer="720"/>\n',
    '    </w:sectPr>\n',
    '  </w:pPr>\n',
    '</w:p>\n'
  )

  # Insert the section break before the first heading
  doc_content <- paste0(
    substr(doc_content, 1, intro_match_absolute - 1),
    section_break,
    substr(doc_content, intro_match_absolute, nchar(doc_content))
  )

  # Now update the last section (which will become section 4) to have arabic numbering
  # Find the last section
  sectpr_pattern <- '(?s)<w:sectPr[^>]*>.*?</w:sectPr>'
  sections <- gregexpr(sectpr_pattern, doc_content, perl = TRUE)

  if (sections[[1]][1] != -1) {
    num_sections <- length(sections[[1]])
    match_starts <- sections[[1]]
    match_lengths <- attr(sections[[1]], "match.length")
    last_start <- match_starts[num_sections]
    last_length <- match_lengths[num_sections]
    last_section <- substr(doc_content, last_start, last_start + last_length - 1)

    # Remove any existing pgNumType and add arabic numbering
    last_section_modified <- gsub('<w:pgNumType[^>]*/?>', '', last_section, perl = TRUE)
    last_section_modified <- sub(
      '(<w:sectPr[^>]*>)',
      '\\1\n      <w:pgNumType w:fmt="decimal" w:start="1"/>',
      last_section_modified,
      perl = TRUE
    )

    # Replace the last section in the document
    escaped_pattern <- gsub("([\\[\\](){}^$.|*+?\\\\])", "\\\\\\1", last_section, perl = TRUE)
    doc_content <- gsub(escaped_pattern, last_section_modified, doc_content, perl = TRUE)
  }

  writeLines(doc_content, doc_xml_path)

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)

  setwd(temp_dir)
  files <- list.files(recursive = TRUE, full.names = FALSE, include.dirs = FALSE, all.files = TRUE, no.. = TRUE)
  zip::zip(zipfile = file.path(old_wd, docx_path), files = files, mode = "mirror", include_directories = FALSE)

  invisible(docx_path)
}

make_auto_fig_alt_hook <- function() {
  fig_counters <- new.env(parent = emptyenv())
  fig_counters$main <- 0L
  fig_counters$warned <- FALSE
  appendix_fig_counters <- new.env(parent = emptyenv())

  set_fig_alt <- function(options, fig_alt) {
    if (!is.null(options$fig.alt) && identical(as.character(options$fig.alt), fig_alt)) {
      return(options)
    }
    if (!is.null(options$fig.alt) && !fig_counters$warned) {
      cli::cli_warn(c(
        "csasdown automatically sets figure alt text to CSAS figure numbers.",
        "i" = "User-supplied {.code fig.alt} values are being replaced.",
        "i" = "Set {.code auto_alt_text = FALSE} to manage figure alt text manually."
      ))
      fig_counters$warned <- TRUE
    }
    options$fig.alt <- fig_alt
    if (length(options$fig.alt) == 1L) options$fig.alt <- options$fig.alt[1]
    options
  }

  function(options) {
    if (!isTRUE(options$auto_alt_text)) return(options)
    if (is.null(options$fig.cap)) return(options)

    captions <- options$fig.cap
    if (is.language(captions)) {
      captions <- tryCatch(
        eval(captions, knitr::knit_global()),
        error = function(e) ""
      )
    }
    captions <- captions[!is.na(captions)]
    if (!length(captions)) return(options)

    fig_count <- length(captions)
    fig_cap_pre <- options$fig.cap.pre
    appendix_letter <- NULL
    if (!is.null(fig_cap_pre) && length(fig_cap_pre) && !is.na(fig_cap_pre[1])) {
      appendix_match <- regexec("^Figure ([A-Z])\\.?$", fig_cap_pre[1], perl = TRUE)
      appendix_parts <- regmatches(fig_cap_pre[1], appendix_match)[[1]]
      if (length(appendix_parts) == 2L) {
        appendix_letter <- appendix_parts[2]
      }
    }

    if (!is.null(appendix_letter)) {
      current <- appendix_fig_counters[[appendix_letter]]
      if (is.null(current)) {
        start_at <- suppressWarnings(as.integer(options$fig.autonum.start_at))
        if (length(start_at) != 1L || is.na(start_at)) start_at <- 1L
        current <- start_at - 1L
      }
      figure_numbers <- current + seq_len(fig_count)
      appendix_fig_counters[[appendix_letter]] <- max(figure_numbers)
      return(set_fig_alt(options, paste0("Figure ", appendix_letter, figure_numbers)))
    }

    figure_numbers <- fig_counters$main + seq_len(fig_count)
    fig_counters$main <- max(figure_numbers)
    set_fig_alt(options, paste0("Figure ", figure_numbers))
  }
}

#' Warn once about out.width/out.height values that give unexpected sizes
#'
#' knitr treats numeric `out.width`/`out.height` as pixels, so a value such as
#' `out.width = 6.5` gives a tiny figure. A percentage `out.height` is taken
#' relative to the text width in Word, which distorts the figure.
#' @keywords internal
#' @noRd
make_out_size_hook <- function() {
  warned_px <- FALSE
  warned_pct <- FALSE
  function(options) {
    if (!warned_px) {
      for (opt in c("out.width", "out.height")) {
        x <- options[[opt]]
        if (is.numeric(x) && length(x) == 1L && x < 20) {
          cli::cli_warn(c(
            "{.code {opt} = {x}} is interpreted by knitr as {x} pixels.",
            "i" = "Use a string with units instead, e.g. {.code {opt} = \"{x}in\"} or {.code \"100%\"}."
          ))
          warned_px <<- TRUE
          break
        }
      }
    }
    h <- options$out.height
    if (!warned_pct && is.character(h) && length(h) == 1L && grepl("%\\s*$", h)) {
      cli::cli_warn(c(
        "{.code out.height = \"{h}\"} is relative to the text width in Word and will distort the figure.",
        "i" = "Set only {.code out.width} so the height follows the image's aspect ratio."
      ))
      warned_pct <<- TRUE
    }
    options
  }
}

#' Base function for creating CSAS docx output formats
#'
#' @description Internal function that contains shared logic for all CSAS docx
#' output formats (resdoc, fsar, sr, techreport, manureport, datareport). This eliminates code duplication
#' across the different format functions.
#'
#' @param reference_docx Filename of reference .docx template
#' @param link_citations Logical, whether to enable link-citations metadata
#' @param template_dir Directory containing the reference template
#' @param use_pandoc_highlight Logical, whether to include pandoc highlight arg
#' @param ... Additional arguments passed to officedown::rdocx_document()
#' @return An officedown-based output format configured for CSAS documents
#' @keywords internal
#' @noRd
.csasdown_docx_base <- function(
  reference_docx,
  link_citations = TRUE,
  template_dir = "csas-docx",
  use_pandoc_highlight = TRUE,
  ...
) {
  dots <- list(...)
  french <- isTRUE(dots$french)
  dots$french <- NULL
  csl_path <- if (french) "csl/csas-french.csl" else "csl/csas.csl"

  lua_filter <- system.file(
    "rmarkdown", "lua", "loose-lists.lua",
    package = "csasdown"
  )

  default_pandoc_args <- c()
  if (nzchar(lua_filter)) {
    default_pandoc_args <- c(
      default_pandoc_args,
      "--lua-filter", lua_filter
    )
  }
  if (use_pandoc_highlight) {
    default_pandoc_args <- c(default_pandoc_args, get_pandoc_highlight_arg())
  }
  link_citations_value <- if (link_citations) "true" else "false"
  default_pandoc_args <- c(
    default_pandoc_args,
    "--metadata", paste0("link-citations=", link_citations_value),
    "--csl", csl_path
  )

  user_pandoc_args <- dots$pandoc_args
  pandoc_args <- c(default_pandoc_args, user_pandoc_args)
  dots$pandoc_args <- NULL

  ref_docx_path <- system.file(template_dir, reference_docx, package = "csasdown")
  if (!nzchar(ref_docx_path)) {
    cli::cli_abort("Reference template {.file {reference_docx}} not found in {.val {template_dir}}.")
  }

  args <- c(
    dots,
    list(
      base_format = "bookdown::word_document2",
      number_sections = FALSE,
      pandoc_args = pandoc_args,
      tables = list(
        style = "Body Text",
        layout = "autofit",
        caption = list(
          style = "Table Caption",
          pre = if (french) "Tableau" else "Table", sep = ". ",
          fp_text = officer::fp_text_lite(bold = FALSE)
        ),
        conditional = list(
          first_row = TRUE, first_column = FALSE, last_row = FALSE,
          last_column = FALSE, no_hband = FALSE, no_vband = TRUE
        )
      ),
      plots = list(
        style = "Caption - Figure",
        align = "center",
        caption = list(
          style = "Caption - Figure",
          pre = "Figure ", sep = ". ",
          fp_text = officer::fp_text_lite(bold = FALSE)
        )
      ),
      lists = list(
        ol.style = "ol style",
        ul.style = "ul style"
      ),
      mapstyles = list(
        "Body Text" = c("Normal", "First Paragraph")
      ),
      reference_docx = ref_docx_path
    )
  )

  base <- do.call(officedown::rdocx_document, args)

  base$knitr$opts_chunk$fig.align <- "center"
  base$knitr$opts_chunk$ft.align <- "center"
  base$knitr$opts_chunk$collapse <- TRUE
  base$knitr$opts_chunk$warning <- FALSE
  base$knitr$opts_chunk$message <- FALSE
  base$knitr$opts_chunk$echo <- FALSE
  base$knitr$opts_chunk$comment <- "#>"
  base$knitr$opts_chunk$dev <- "png"
  base$knitr$opts_chunk$auto_asp <- TRUE
  base$knitr$opts_chunk$auto_alt_text <- TRUE

  base$knitr$opts_hooks$auto_asp <- function(options) {
    if (!isTRUE(options$auto_asp)) return(options)
    default_fig_asp <- knitr::opts_chunk$get("fig.asp")
    has_chunk_fig_asp <- !is.null(options$fig.asp) &&
      (is.null(default_fig_asp) || !isTRUE(all.equal(options$fig.asp, default_fig_asp)))
    if (has_chunk_fig_asp) return(options)
    code <- paste(options$code, collapse = "\n")
    m <- regexpr(
      '(?:knitr::)?include_graphics\\(\\s*["\']([^"\']+)["\']',
      code, perl = TRUE
    )
    if (m == -1L) return(options)
    path <- substr(
      code,
      attr(m, "capture.start")[1L],
      attr(m, "capture.start")[1L] + attr(m, "capture.length")[1L] - 1L
    )
    if (!file.exists(path)) return(options)
    dims <- get_image_dimensions(path)
    if (is.null(dims)) return(options)
    options$fig.asp <- dims$height / dims$width
    options
  }
  base$knitr$opts_hooks$auto_alt_text <- make_auto_fig_alt_hook()
  out_size_hook <- make_out_size_hook()
  base$knitr$opts_hooks$out.width <- out_size_hook
  base$knitr$opts_hooks$out.height <- out_size_hook

  base <- add_caption_fix_postprocessor(base, reference_docx = ref_docx_path)

  base
}

#' Build the citation string for a tech/data/manuscript report
#'
#' @param x Parsed index.Rmd YAML with `parse_author_field()` results added
#' @param french Use the French fields?
#' @param prefix Series abbreviation, e.g. "Can. Tech. Rep. Fish. Aquat. Sci."
#' @keywords internal
#' @noRd
report_citation <- function(x, french, prefix) {
  lang <- if (french) "french" else "english"
  one_line <- function(v) trimws(gsub("\n", " ", v))
  paste0(
    one_line(x[[paste0(lang, "_author_list")]]), " ",
    x$year, ". ",
    one_line(x[[paste0(lang, "_title")]]), ". ",
    prefix, " ", x$report_number, ": ",
    x[[paste0(lang, "_preamble_pages")]], " + ", x[[paste0(lang, "_content_pages")]], " p. ",
    "https://doi.org/", trimws(x[[paste0(lang, "_doi")]])
  )
}

#' Remove all-caps from the TOC styles of a .docx
#'
#' The TOC styles capitalise whole entries, which also makes roman page
#' numbers uppercase.
#'
#' @keywords internal
#' @noRd
uncap_toc_styles <- function(docx_path) {
  dir <- tempfile()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::unzip(docx_path, exdir = dir)
  styles_path <- file.path(dir, "word", "styles.xml")
  styles <- paste(readLines(styles_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  toc <- gregexpr('(?s)<w:style [^>]*w:styleId="TOC[123]".*?</w:style>', styles, perl = TRUE)
  regmatches(styles, toc) <- lapply(regmatches(styles, toc), sub, pattern = "<w:caps/>", replacement = "", fixed = TRUE)
  writeLines(styles, styles_path, useBytes = TRUE)
  zip_docx_dir(dir, docx_path)
}

#' Build the contents, abstract and resume pages of a report
#'
#' The pages are written as markdown, converted with pandoc using the report's
#' content template (so heading and body styles match), and a table of contents
#' field is inserted. The abstract in the document language comes first.
#'
#' @param prefixes Named character vector of series abbreviations
#'   (`english`, `french`)
#' @param reference_docx Path to the report's content template
#' @param target Output .docx path
#' @keywords internal
#' @noRd
build_report_abstracts_docx <- function(x, french, prefixes, reference_docx, target) {
  page_break <- "```{=openxml}\n<w:p><w:r><w:br w:type=\"page\"/></w:r></w:p>\n```"
  # Word only imports styles used in an embedded part; without these the
  # TOC levels fall back to the host document's Times New Roman defaults.
  toc_style_anchors <- paste0(
    "```{=openxml}\n",
    paste0('<w:p><w:pPr><w:pStyle w:val="TOC', 1:3, '"/><w:rPr><w:vanish/></w:rPr></w:pPr></w:p>', collapse = ""),
    "\n```"
  )
  abstract_md <- function(lang) {
    is_french <- lang == "french"
    c(
      paste("#", if (is_french) "R\u00c9SUM\u00c9" else "ABSTRACT"),
      "",
      paste0("::: {custom-style=\"citation\"}\n", report_citation(x, is_french, prefixes[[lang]]), "\n:::"),
      "",
      trimws(x[[paste0(lang, "_abstract")]])
    )
  }
  langs <- if (french) c("french", "english") else c("english", "french")

  md <- c(
    paste0("::: {custom-style=\"TABLE OF CONTENTS\"}\n",
      if (french) "TABLE DES MATI\u00c8RES" else "CONTENTS", "\n:::"),
    "",
    "TOCPLACEHOLDER",
    "",
    page_break,
    "",
    abstract_md(langs[1]),
    "",
    page_break,
    "",
    abstract_md(langs[2]),
    "",
    toc_style_anchors
  )

  md_file <- tempfile(fileext = ".md")
  on.exit(unlink(md_file), add = TRUE)
  writeLines(md, md_file, useBytes = TRUE)
  tmp <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp), add = TRUE)
  rmarkdown::pandoc_convert(
    md_file, to = "docx", output = tmp,
    options = c("--reference-doc", reference_docx)
  )

  uncap_toc_styles(tmp)

  officer::read_docx(tmp) |>
    officer::cursor_reach(keyword = "TOCPLACEHOLDER") |>
    officer::body_add_toc(level = 2) |>
    officer::cursor_reach(keyword = "TOCPLACEHOLDER") |>
    officer::body_remove() |>
    print(target = target)
  invisible(target)
}

#' Assemble a tech/data/manuscript report from its parts with page numbering
#'
#' Cover and series pages are unnumbered, the title page and colophon use
#' lower roman numerals (hidden on the title page) and also cover the contents,
#' abstract and resume pages, and the content restarts
#' at arabic 1.
#'
#' @param target Output .docx path
#' @keywords internal
#' @noRd
assemble_report_docx <- function(target, frontmatter = "tmp-frontmatter.docx",
                                 titlepage = "tmp-titlepage.docx",
                                 colophon = "tmp-colophon.docx",
                                 abstracts = "tmp-abstracts.docx",
                                 content = "tmp-content.docx") {
  page_footer <- officer::block_list(
    officer::fpar(
      officer::run_word_field("PAGE", prop = officer::fp_text_lite(font.size = 10)),
      fp_p = officer::fp_par(text.align = "center", border.top = officer::fp_border(width = 0.5))
    )
  )
  section <- function(type = "nextPage", ...) {
    officer::prop_section(
      page_size = officer::page_size(orient = "portrait", width = 8.5, height = 11),
      page_margins = officer::page_mar(
        bottom = 1, top = 1, right = 1, left = 1, header = 0.5, footer = 0.5
      ),
      type = type,
      ...
    )
  }

  for (part in c(content, abstracts)) {
    officer::read_docx(part) |>
      officer::body_set_default_section(section()) |>
      print(target = part)
  }
  content_breaks <- prepare_embedded_sections(content)

  doc <- officer::read_docx(frontmatter) |>
    officer::body_end_block_section(officer::block_section(section(type = "continuous"))) |>
    officer::body_add_docx(titlepage) |>
    officer::body_add_break(pos = "after") |>
    officer::body_add_docx(colophon) |>
    officer::body_add_break(pos = "after") |>
    officer::body_add_docx(abstracts) |>
    officer::body_end_block_section(officer::block_section(section(
      footer_default = page_footer,
      footer_first = officer::block_list(officer::fpar(""))
    ))) |>
    officer::body_add_docx(content) |>
    officer::body_set_default_section(section(footer_default = page_footer)) |>
    officer::docx_set_settings(even_and_odd_headers = FALSE)
  print(doc, target = target)

  set_section_page_numbering(target, format = "lowerRoman", start = 1, section_index = 3)
  set_section_page_numbering(target,
    format = "decimal", start = if (content_breaks == 0) 1, section_index = -1
  )
  invisible(target)
}

#' Right-align equation numbers and number appendix equations
#'
#' @description Bookdown appends a centred, plain-text "(n)" to labelled
#' equations, numbered continuously through the appendices. This moves the
#' number to the right margin with Word's equation-array `#` separator,
#' restarts the numbering in each appendix (A.1, A.2, ...), and updates the
#' matching "Equation (n)" cross-references.
#'
#' @param xml_content Character string of document.xml content.
#' @return Modified XML content.
#' @noRd
fix_equation_numbers_xml <- function(xml_content) {
  space <- "[\\s\u2000-\u200a\u00a0]"
  spacer <- paste0("<m:r>\\s*<m:t[^>]*>", space, "+</m:t>")
  math_pattern <- "(?s)<m:oMath>(?:(?!</m:oMath>).)*</m:oMath>"
  tag_pattern <- paste0("(?s)", spacer, "\\s*</m:r>(?:\\s*<m:r>(?:(?!</m:r>).)*</m:r>)*\\s*</m:oMath>$")

  math_pos <- gregexpr(math_pattern, xml_content, perl = TRUE)[[1]]
  if (math_pos[1] == -1) return(xml_content)
  math <- regmatches(xml_content, list(math_pos))[[1]]

  tag_text <- function(x) {
    tag <- sub(paste0("(?s).*(", spacer, ".*)$"), "\\1", x, perl = TRUE)
    t <- regmatches(tag, gregexpr("(?<=>)[^<>]+(?=</m:t>)", tag, perl = TRUE))[[1]]
    sub("^\\((\\d+)\\)$", "\\1", gsub(paste0(space, "+"), "", paste(t, collapse = ""), perl = TRUE))
  }
  old <- ifelse(grepl(tag_pattern, math, perl = TRUE), vapply(math, tag_text, ""), NA)
  numbered <- grepl("^\\d+$", old)
  if (!any(numbered)) return(xml_content)

  heading_pos <- gregexpr("<w:t[^>]*>APPENDIX [A-Z](?=\\.|\\s|</w:t>)", xml_content, perl = TRUE)[[1]]
  letters_found <- if (heading_pos[1] == -1) {
    character(0)
  } else {
    sub(".*APPENDIX ([A-Z]).*", "\\1", regmatches(xml_content, list(heading_pos))[[1]])
  }

  group <- vapply(math_pos, function(p) {
    n <- sum(heading_pos != -1 & heading_pos < p)
    if (n > 0) letters_found[n] else ""
  }, "")
  new <- rep(NA_character_, length(math))
  idx <- ave(seq_along(math), group, FUN = function(i) cumsum(numbered[i]))
  new[numbered] <- ifelse(group[numbered] == "", idx[numbered], paste0(group[numbered], ".", idx[numbered]))

  run <- function(text) {
    paste0('<m:r><m:rPr><m:sty m:val="p"/></m:rPr><m:t>', text, "</m:t></m:r>")
  }
  label_run <- function(text) {
    paste0(
      '<m:r><m:rPr><m:nor/></m:rPr><w:rPr><w:rFonts w:ascii="Cambria Math" w:hAnsi="Cambria Math"/></w:rPr><m:t>',
      text, "</m:t></m:r>"
    )
  }
  math[numbered] <- vapply(which(numbered), function(i) {
    body <- sub(paste0("(?s)^<m:oMath>(.*)", spacer, ".*$"), "\\1", math[i], perl = TRUE)
    paste0(
      '<m:oMath><m:eqArr><m:eqArrPr><m:maxDist m:val="1"/></m:eqArrPr><m:e>',
      body, run("#"), "<m:d><m:e>", label_run(new[i]), "</m:e></m:d></m:e></m:eqArr></m:oMath>"
    )
  }, "")
  regmatches(xml_content, list(math_pos)) <- list(math)

  renumber <- setNames(new[numbered], old[numbered])
  ref_pattern <- "(?<=Equation )\\((\\d+)\\)"
  ref_pos <- gregexpr(ref_pattern, xml_content, perl = TRUE)
  refs <- regmatches(xml_content, ref_pos)[[1]]
  if (length(refs)) {
    key <- gsub("[()]", "", refs)
    regmatches(xml_content, ref_pos) <- list(paste0("(", ifelse(key %in% names(renumber), renumber[key], key), ")"))
  }
  xml_content
}
