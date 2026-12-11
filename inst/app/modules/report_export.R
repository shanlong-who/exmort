report_pandoc <- function() {
  pandoc <- unname(Sys.which("pandoc"))
  if (nzchar(pandoc)) return(pandoc)
  bundled <- Sys.getenv("RSTUDIO_PANDOC")
  if (!nzchar(bundled)) return("")
  executable <- if (.Platform$OS.type == "windows") "pandoc.exe" else "pandoc"
  pandoc <- file.path(bundled, executable)
  if (file.exists(pandoc)) pandoc else ""
}

report_pdf_engine <- function() {
  if (grepl("emscripten", R.version$platform, fixed = TRUE) || !nzchar(report_pandoc())) return("")
  engine <- unname(Sys.which("xelatex"))
  if (nzchar(engine)) return(engine)
  if (!requireNamespace("tinytex", quietly = TRUE)) return("")
  root <- tinytex::tinytex_root()
  if (is.null(root) || !nzchar(root)) return("")
  pattern <- if (.Platform$OS.type == "windows") "^xelatex[.]exe$" else "^xelatex$"
  engines <- list.files(file.path(root, "bin"), pattern = pattern, recursive = TRUE, full.names = TRUE)
  if (length(engines)) engines[[1L]] else ""
}

render_report_pdf <- function(html_file, file, engine = report_pdf_engine()) {
  pandoc <- report_pandoc()
  if (!nzchar(engine) || !nzchar(pandoc)) stop("PDF export requires Pandoc and XeLaTeX. Use Print / Save as PDF.")
  scratch <- tempfile("exmort-pdf-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  pdf <- file.path(scratch, "report.pdf")
  html <- paste(readLines(html_file, encoding = "UTF-8"), collapse = "\n")
  prefix <- "data:image/png;base64,"
  image.matches <- gregexpr(paste0(prefix, "[A-Za-z0-9+/=]+"), html)[[1L]]
  embedded <- regmatches(html, list(image.matches))[[1L]]
  images <- sprintf("figure-%03d.png", seq_along(embedded))
  for (i in seq_along(embedded)) {
    writeBin(base64enc::base64decode(substring(embedded[[i]], nchar(prefix) + 1L)), file.path(scratch, images[[i]]))
  }
  regmatches(html, list(image.matches)) <- list(images)
  writeLines(enc2utf8(html), file.path(scratch, "report.html"), useBytes = TRUE)

  run_renderer <- function(command, args) {
    log <- suppressWarnings(system2(command, args, stdout = TRUE, stderr = TRUE))
    if (!is.null(attr(log, "status"))) {
      stop(paste(c("PDF rendering failed. Use Print / Save as PDF.", tail(log, 8L)), collapse = "\n"), call. = FALSE)
    }
  }
  withr::with_dir(scratch, {
    run_renderer(pandoc, c("report.html", "--from=html", "--to=latex", "--standalone", "--metadata=title:",
                           "-V", "geometry:landscape,margin=0.55in", "-V", "papersize:a4", "--output=report.tex"))
    # The second pass stabilizes multi-page table widths.
    for (pass in 1:2) run_renderer(engine, c("-interaction=nonstopmode", "-halt-on-error", "report.tex"))
  })
  stopifnot(file.copy(pdf, file, overwrite = TRUE))
}

report_word_sections <- function(html_file) {
  document <- xml2::read_html(html_file)
  report <- xml2::xml_find_first(document, "//div[@class='who-report-doc']")
  blocks <- xml2::xml_find_all(report, ".//h1|.//h2|.//h3|.//h4|.//p|.//table|.//img|.//div[@class='report-meta']")

  lapply(blocks, function(block) {
    tag <- xml2::xml_name(block)
    if (tag == "img") {
      src <- xml2::xml_attr(block, "src")
      prefix <- "data:image/png;base64,"
      if (is.na(src) || !startsWith(src, prefix)) return(NULL)
      return(list(type = "image", value = base64enc::base64decode(substring(src, nchar(prefix) + 1L))))
    }
    if (tag == "table") {
      headers <- xml2::xml_text(xml2::xml_find_all(block, "./thead/tr/th"), trim = TRUE)
      rows <- xml2::xml_find_all(block, "./tbody/tr")
      rows <- lapply(rows, function(row) xml2::xml_text(xml2::xml_find_all(row, "./td"), trim = TRUE))
      return(list(type = "table", value = list(headers = headers, rows = rows)))
    }
    style <- switch(tag, h1 = "Heading1", h2 = "Heading2", h3 = "Heading3", h4 = "Heading3", "Normal")
    text <- xml2::xml_text(block, trim = TRUE)
    list(type = "text", value = text, style = style)
  })
}

render_report_docx <- function(html_file, file) {
  # Package standard OOXML without mutating XML documents in webR.
  root <- tempfile("exmort-report-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  for (path in c("_rels", "word/_rels", "word/media", "docProps")) {
    dir.create(file.path(root, path), recursive = TRUE, showWarnings = FALSE)
  }
  xml_escape <- function(value) htmltools::htmlEscape(as.character(value), attribute = TRUE)
  paragraph <- function(value, style = "Normal", header = FALSE, small = FALSE) {
    paste0('<w:p><w:pPr><w:pStyle w:val="', style, '"/></w:pPr><w:r><w:rPr>',
           if (header) '<w:b/><w:color w:val="FFFFFF"/>' else '',
           if (small) '<w:sz w:val="16"/>' else '',
           '</w:rPr><w:t xml:space="preserve">', xml_escape(value), '</w:t></w:r></w:p>')
  }
  body <- character()
  relationships <- character()
  image.index <- 0L
  for (section in Filter(Negate(is.null), report_word_sections(html_file))) {
    value <- section$value
    if (section$type == "text") {
      body <- c(body, paragraph(value, section$style))
    } else if (section$type == "image") {
      image.index <- image.index + 1L
      image.name <- sprintf("image-%03d.png", image.index)
      writeBin(value, file.path(root, "word/media", image.name))
      dimensions <- readBin(value[17:24], integer(), n = 2, size = 4, endian = "big")
      width <- min(8.8, 5.7 * dimensions[[1]] / dimensions[[2]])
      height <- width * dimensions[[2]] / dimensions[[1]]
      cx <- sprintf("%.0f", width * 914400)
      cy <- sprintf("%.0f", height * 914400)
      id <- paste0("rId", image.index + 2L)
      relationships <- c(relationships, sprintf('<Relationship Id="%s" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/image" Target="media/%s"/>', id, image.name))
      body <- c(body, paste0('<w:p><w:r><w:drawing><wp:inline distT="0" distB="0" distL="0" distR="0">',
        '<wp:extent cx="', cx, '" cy="', cy, '"/><wp:docPr id="', image.index, '" name="', image.name, '"/>',
        '<a:graphic><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/picture"><pic:pic>',
        '<pic:nvPicPr><pic:cNvPr id="', image.index, '" name="', image.name, '"/><pic:cNvPicPr/></pic:nvPicPr>',
        '<pic:blipFill><a:blip r:embed="', id, '"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill>',
        '<pic:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="', cx, '" cy="', cy, '"/></a:xfrm>',
        '<a:prstGeom prst="rect"><a:avLst/></a:prstGeom></pic:spPr>',
        '</pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>'))
    } else if (section$type == "table") {
      if (!length(value$rows) || !length(value$headers)) next
      cell.length <- apply(do.call(rbind, c(list(value$headers), value$rows)), 2L, function(x) max(nchar(x)))
      weight <- pmax(6L, pmin(26L, cell.length))
      widths <- floor(15110 * weight / sum(weight))
      row_xml <- function(values, header = FALSE) {
        cells <- vapply(seq_along(values), function(i) paste0(
          '<w:tc><w:tcPr><w:tcW w:w="', widths[[i]], '" w:type="dxa"/>',
          if (header) '<w:shd w:fill="0072B2"/>' else '', '</w:tcPr>',
          paragraph(values[[i]], header = header, small = TRUE), '</w:tc>'), character(1))
        paste0('<w:tr><w:trPr><w:cantSplit/>', if (header) '<w:tblHeader/>' else '',
               '</w:trPr>', paste0(cells, collapse = ''), '</w:tr>')
      }
      rows <- c(row_xml(value$headers, TRUE), vapply(value$rows, row_xml, character(1)))
      borders <- paste0(vapply(c("top", "left", "bottom", "right", "insideH", "insideV"),
                              function(side) sprintf('<w:%s w:val="single" w:sz="4" w:color="D9E2E8"/>', side), character(1)), collapse = '')
      body <- c(body, paste0('<w:tbl><w:tblPr><w:tblW w:w="5000" w:type="pct"/><w:tblLayout w:type="autofit"/>',
                             '<w:tblBorders>', borders, '</w:tblBorders></w:tblPr><w:tblGrid>',
                             paste0(sprintf('<w:gridCol w:w="%d"/>', widths), collapse = ''),
                             '</w:tblGrid>', paste0(rows, collapse = ''), '</w:tbl>'),
                '<w:p><w:pPr><w:spacing w:before="0" w:after="0" w:line="70" w:lineRule="exact"/></w:pPr></w:p>')
    }
  }
  write_xml <- function(path, text) writeLines(paste0('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>', text), file.path(root, path), useBytes = TRUE)
  write_xml("word/document.xml", paste0(
    '<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing" xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture"><w:body>',
    paste0(body, collapse = ''), '<w:sectPr><w:pgSz w:w="16838" w:h="11906" w:orient="landscape"/><w:pgMar w:top="864" w:right="864" w:bottom="864" w:left="864" w:header="400" w:footer="400" w:gutter="0"/></w:sectPr></w:body></w:document>'))
  write_xml("word/styles.xml", paste0('<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"><w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:sz w:val="20"/></w:rPr></w:rPrDefault><w:pPrDefault><w:pPr><w:spacing w:after="100"/></w:pPr></w:pPrDefault></w:docDefaults><w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style>',
    paste0(vapply(1:3, function(level) sprintf('<w:style w:type="paragraph" w:styleId="Heading%d"><w:name w:val="heading %d"/><w:basedOn w:val="Normal"/><w:pPr><w:keepNext/><w:spacing w:before="200"/><w:outlineLvl w:val="%d"/></w:pPr><w:rPr><w:b/><w:color w:val="0072B2"/><w:sz w:val="%d"/></w:rPr></w:style>', level, level, level - 1L, c(36, 28, 22)[[level]]), character(1)), collapse = ''), '</w:styles>'))
  write_xml("word/settings.xml", '<w:settings xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"><w:defaultTabStop w:val="720"/></w:settings>')
  relationship.root <- 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
  write_xml("word/_rels/document.xml.rels", paste0('<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
    sprintf('<Relationship Id="rId1" Type="%sstyles" Target="styles.xml"/><Relationship Id="rId2" Type="%ssettings" Target="settings.xml"/>', relationship.root, relationship.root), paste0(relationships, collapse = ''), '</Relationships>'))
  write_xml("_rels/.rels", paste0('<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="', relationship.root, 'officeDocument" Target="word/document.xml"/><Relationship Id="rId2" Type="http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties" Target="docProps/core.xml"/><Relationship Id="rId3" Type="', relationship.root, 'extended-properties" Target="docProps/app.xml"/></Relationships>'))
  write_xml("docProps/core.xml", '<cp:coreProperties xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties" xmlns:dc="http://purl.org/dc/elements/1.1/"><dc:title>All-Cause and Excess Mortality Report</dc:title></cp:coreProperties>')
  write_xml("docProps/app.xml", '<Properties xmlns="http://schemas.openxmlformats.org/officeDocument/2006/extended-properties"><Application>Excess Mortality Calculator</Application></Properties>')
  write_xml("[Content_Types].xml", '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Default Extension="png" ContentType="image/png"/><Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/><Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/><Override PartName="/word/settings.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.settings+xml"/><Override PartName="/docProps/core.xml" ContentType="application/vnd.openxmlformats-package.core-properties+xml"/><Override PartName="/docProps/app.xml" ContentType="application/vnd.openxmlformats-officedocument.extended-properties+xml"/></Types>')
  zip::zip(zipfile = file, files = list.files(root, recursive = TRUE, all.files = TRUE, no.. = TRUE),
           root = root, mode = "mirror", include_directories = FALSE)
  file
}
