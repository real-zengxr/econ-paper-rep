ghostscript_path <- function() Sys.which(c("gs", "gswin64c", "gswin32c"))[[1]]

ghostscript_page_count <- function(gs, pdf) {
  escaped <- gsub("([\\\\()])", "\\\\\\1", pdf, perl = TRUE)
  result <- processx::run(gs, c(
    "-q", "-dNODISPLAY", paste0("--permit-file-read=", pdf),
    "-c", paste0("(", escaped, ") (r) file runpdfbegin pdfpagecount = quit")
  ), error_on_status = FALSE)
  count <- suppressWarnings(as.integer(trimws(result$stdout)))
  if (result$status != 0L || is.na(count) || count < 1L) 1L else count
}

extract_pdf_pages <- function(pdf, work_dir) {
  if (is_installed("pdftools")) {
    return(list(pages = pdftools::pdf_text(pdf), engine = "pdftools", ocr = FALSE))
  }

  gs <- ghostscript_path()
  if (!nzchar(gs)) {
    abort_paperrep(c(
      "No PDF text engine is available.",
      "i" = "Install the R package 'pdftools' or Ghostscript."
    ))
  }
  page_count <- ghostscript_page_count(gs, pdf)
  pages <- vapply(seq_len(page_count), function(page) {
    text_path <- fs::path(work_dir, sprintf("page-%03d.txt", page))
    run_checked(gs, c(
      "-q", "-dNOPAUSE", "-dBATCH", "-sDEVICE=txtwrite",
      paste0("-dFirstPage=", page), paste0("-dLastPage=", page),
      paste0("-sOutputFile=", text_path), pdf
    ), paste("Ghostscript could not extract PDF text from page", page))
    paste(readLines(text_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  }, character(1))
  list(pages = pages, engine = "ghostscript", ocr = FALSE)
}

render_pdf_pages <- function(pdf, pages_dir, dpi = 144L) {
  ensure_dir(pages_dir)
  if (is_installed("pdftools")) {
    info <- pdftools::pdf_info(pdf)
    paths <- fs::path(pages_dir, sprintf("page-%03d.png", seq_len(info$pages)))
    for (i in seq_len(info$pages)) {
      bitmap <- pdftools::pdf_render_page(pdf, page = i, dpi = dpi)
      png::writePNG(bitmap, paths[[i]])
    }
    return(paths)
  }
  gs <- ghostscript_path()
  if (!nzchar(gs)) return(character())
  pattern <- fs::path(pages_dir, "page-%03d.png")
  run_checked(gs, c(
    "-q", "-dNOPAUSE", "-dBATCH", "-sDEVICE=pngalpha",
    paste0("-r", dpi), paste0("-sOutputFile=", pattern), pdf
  ), "Ghostscript could not render PDF pages.")
  fs::dir_ls(pages_dir, glob = "*.png", type = "file")
}

find_exhibit_captions <- function(pages) {
  pattern <- "(?i)^\\s*((?:table|figure|fig[.])\\s+(?:[A-Z]?[0-9]+|[IVX]+)[.:-].*)$"
  found <- list()
  for (page in seq_along(pages)) {
    lines <- strsplit(pages[[page]], "\n", fixed = TRUE)[[1]]
    indices <- grep(pattern, lines, perl = TRUE)
    for (index in indices) {
      caption <- trimws(sub(pattern, "\\1", lines[[index]], perl = TRUE))
      context_end <- min(length(lines), index + 30L)
      context <- trimws(paste(lines[index:context_end], collapse = "\n"))
      found[[length(found) + 1L]] <- list(
        id = sprintf("exhibit-%02d", length(found) + 1L),
        page = page,
        kind = if (grepl("(?i)^table", caption, perl = TRUE)) "table" else "figure",
        caption = caption,
        context = context,
        confidence = "candidate"
      )
    }
  }
  found
}

write_candidate_table <- function(context, path) {
  lines <- strsplit(context, "\n", fixed = TRUE)[[1]]
  lines <- trimws(lines[nzchar(trimws(lines))])
  if (length(lines) < 2L) return(FALSE)
  cells <- strsplit(lines, "(?:\\t+| {2,})", perl = TRUE)
  width <- max(lengths(cells))
  if (width < 2L) return(FALSE)
  matrix <- t(vapply(cells, function(x) c(x, rep(NA_character_, width - length(x))), character(width)))
  frame <- as.data.frame(matrix, stringsAsFactors = FALSE)
  names(frame) <- paste0("column_", seq_len(width))
  utils::write.csv(frame, path, row.names = FALSE, na = "")
  TRUE
}

maybe_ocr_pages <- function(pdf, pages, pages_dir) {
  has_text <- sum(nchar(trimws(pages))) >= 200L
  if (has_text || !is_installed("tesseract")) return(list(pages = pages, ocr = FALSE))
  rendered <- render_pdf_pages(pdf, pages_dir)
  engine <- tesseract::tesseract("eng")
  list(pages = vapply(rendered, tesseract::ocr, character(1), engine = engine), ocr = TRUE)
}

#' Extract evidence from a paper PDF without modifying it
#' @param pdf Path to the source paper PDF.
#' @param evidence_dir Directory for extracted text, page renders, and metadata.
#' @export
extract_paper <- function(pdf, evidence_dir) {
  pdf <- require_file(pdf, "Paper PDF")
  evidence_dir <- ensure_dir(evidence_dir)
  work_dir <- ensure_dir(fs::path(evidence_dir, "work"))
  pages_dir <- ensure_dir(fs::path(evidence_dir, "pages"))

  extracted <- extract_pdf_pages(pdf, work_dir)
  ocr <- maybe_ocr_pages(pdf, extracted$pages, pages_dir)
  pages <- ocr$pages
  rendered <- render_pdf_pages(pdf, pages_dir)
  exhibits <- find_exhibit_captions(pages)

  write_utf8(paste(pages, collapse = "\n\n--- PAGE BREAK ---\n\n"), fs::path(evidence_dir, "paper-text.txt"))
  exhibits_dir <- ensure_dir(fs::path(evidence_dir, "exhibits"))
  for (item in exhibits) {
    write_utf8(item$context, fs::path(exhibits_dir, paste0(item$id, ".txt")))
    if (identical(item$kind, "table")) {
      candidate <- fs::path(exhibits_dir, paste0(item$id, "-candidate.csv"))
      item$table_candidate <- if (write_candidate_table(item$context, candidate)) relative_path(candidate, evidence_dir) else NULL
    }
    if (length(rendered) >= item$page) {
      target <- fs::path(exhibits_dir, paste0(item$id, "-page.png"))
      if (!fs::file_exists(target)) fs::file_copy(rendered[[item$page]], target)
      item$paper_image <- relative_path(target, evidence_dir)
    }
    exhibits[[match(item$id, vapply(exhibits, `[[`, character(1), "id"))]] <- item
  }
  metadata <- list(
    source = basename(pdf),
    sha256 = digest::digest(file = pdf, algo = "sha256", serialize = FALSE),
    page_count = length(pages),
    text_engine = extracted$engine,
    ocr_used = ocr$ocr,
    exhibits = exhibits
  )
  write_utf8(jsonlite::toJSON(metadata, pretty = TRUE, auto_unbox = TRUE), fs::path(evidence_dir, "paper.json"))
  fs::dir_delete(work_dir)
  metadata
}
