# =============================================================================
# docx_landscape_sections.R -- turn marked pages of a rendered .docx into
# landscape pages (post-render hook in _quarto.yml; same approach as srps).
#
# Word sets page orientation per SECTION, not per page. A <w:sectPr> inside a
# paragraph describes the section that ENDS at that paragraph; the last
# section's properties sit directly under <w:body>.
#
# The .qmd files mark section ends with empty paragraphs styled
#   SectionBreakPortrait      the section ending here is portrait
#   SectionBreakLandscape     the section ending here is landscape
#   SectionFinalLandscape     the LAST section (to the end of the document)
#                             is landscape. Pandoc shrinks any figure to the
#                             portrait text width, so figures in this last
#                             section are scaled back up to the landscape
#                             text width.
# This script swaps each marker for a real section break. It copies the
# document's own section properties (page numbers, line numbering) and changes
# only the page size, so nothing from the template is lost. Safe to re-run.
# =============================================================================

marker <- function(style) {
  sprintf('<w:p><w:pPr><w:pStyle w:val="%s"/><w:suppressLineNumbers/></w:pPr></w:p>', style)
}

# Word wants <w:type> before <w:pgSz>
add_next_page <- function(sect) sub("(<w:pgSz)", '<w:type w:val="nextPage"/>\\1', sect)

to_landscape <- function(sect) {
  w <- sub('(?s).*<w:pgSz[^>]*w:w="([0-9]+)".*', "\\1", sect, perl = TRUE)
  h <- sub('(?s).*<w:pgSz[^>]*w:h="([0-9]+)".*', "\\1", sect, perl = TRUE)
  sub('<w:pgSz[^>]*/>',
      sprintf('<w:pgSz w:w="%s" w:h="%s" w:orient="landscape"/>', h, w), sect)
}

process_docx <- function(path) {
  if (!file.exists(path)) return(invisible(0))
  tmp <- file.path(tempdir(), paste0("sections_", basename(path)))
  unlink(tmp, recursive = TRUE)
  dir.create(tmp, recursive = TRUE)
  utils::unzip(path, exdir = tmp)

  doc_path <- file.path(tmp, "word", "document.xml")
  doc <- paste(readLines(doc_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

  # The template's own section properties: the last sectPr in the body
  all_sects <- regmatches(doc, gregexpr("(?s)<w:sectPr[^>]*>.*?</w:sectPr>", doc, perl = TRUE))[[1]]
  if (length(all_sects) == 0) stop("No section properties found in ", basename(path))
  base_sect <- all_sects[length(all_sects)]

  as_paragraph <- function(sect) paste0("<w:p><w:pPr><w:suppressLineNumbers/>", sect, "</w:pPr></w:p>")
  portrait_break  <- as_paragraph(add_next_page(base_sect))
  landscape_break <- as_paragraph(to_landscape(add_next_page(base_sect)))

  n <- 0
  for (m in c(marker("SectionBreakPortrait"), marker("SectionBreakLandscape"))) {
    n <- n + lengths(regmatches(doc, gregexpr(m, doc, fixed = TRUE)))
  }
  doc <- gsub(marker("SectionBreakPortrait"),  portrait_break,  doc, fixed = TRUE)
  doc <- gsub(marker("SectionBreakLandscape"), landscape_break, doc, fixed = TRUE)

  if (grepl(marker("SectionFinalLandscape"), doc, fixed = TRUE)) {
    doc <- gsub(marker("SectionFinalLandscape"), "", doc, fixed = TRUE)
    # replace the LAST sectPr (the body's own) with a landscape copy
    pos <- tail(gregexpr("<w:sectPr", doc, fixed = TRUE)[[1]], 1)
    doc <- paste0(substr(doc, 1, pos - 1),
                  sub("(?s)<w:sectPr[^>]*>.*?</w:sectPr>", to_landscape(base_sect),
                      substr(doc, pos, nchar(doc)), perl = TRUE))
    n <- n + 1

    # Figures in the last section: pandoc capped them at the portrait text
    # width; widen them to the landscape text width, keeping the shape.
    twips <- function(attr) as.numeric(sub(sprintf('(?s).*%s="([0-9]+)".*', attr), "\\1", base_sect, perl = TRUE))
    portrait_width  <- (twips("w:w") - twips("w:left") - twips("w:right")) * 635   # EMU
    landscape_width <- (twips("w:h") - twips("w:left") - twips("w:right")) * 635
    last_break <- tail(gregexpr('<w:type w:val="nextPage"/>', doc, fixed = TRUE)[[1]], 1)
    head_part <- substr(doc, 1, last_break)
    tail_part <- substr(doc, last_break + 1, nchar(doc))
    for (tag in c("wp:extent", "a:ext")) {
      pattern <- sprintf('<%s cx="([0-9]+)" cy="([0-9]+)"', tag)
      hits <- gregexpr(pattern, tail_part, perl = TRUE)
      found <- regmatches(tail_part, hits)[[1]]
      for (x in unique(found)) {
        cx <- as.numeric(sub(pattern, "\\1", x, perl = TRUE))
        cy <- as.numeric(sub(pattern, "\\2", x, perl = TRUE))
        if (cx >= portrait_width - 10000) {
          scale <- landscape_width / cx
          tail_part <- gsub(x, sprintf('<%s cx="%.0f" cy="%.0f"', tag, cx * scale, cy * scale),
                            tail_part, fixed = TRUE)
        }
      }
    }
    doc <- paste0(head_part, tail_part)
  }

  writeLines(doc, doc_path, useBytes = TRUE)
  old <- setwd(tmp)
  on.exit(setwd(old), add = TRUE)
  unlink(path)
  utils::zip(path, list.files(".", recursive = TRUE, all.files = TRUE, no.. = TRUE),
             flags = "-q -X")
  message("Applied ", n, " section change(s) in ", basename(path))
  invisible(n)
}

# Quarto lists the files it just rendered; otherwise do both documents
rendered <- strsplit(Sys.getenv("QUARTO_PROJECT_OUTPUT_FILES"), "\n")[[1]]
if (length(rendered) == 0 || all(rendered == "")) {
  root <- tryCatch(here::here(), error = function(e) normalizePath("."))
  rendered <- file.path(root, "04_manuscript", c("manuscript.docx", "supplement.docx"))
}
for (f in rendered[grepl("\\.docx$", rendered)]) process_docx(normalizePath(f, mustWork = FALSE))
