# Small readers and writers for zip, xlsx and docx, so no extra package or
# external zip program is needed.

le <- function(v, size) writeBin(as.integer(v), raw(), size = size, endian = "little")

# gzfile() stores a raw deflate stream and its CRC-32, which is what zip needs.
write_zip <- function(path, files) {
  body <- list(); dir <- list(); at <- 0
  for (nm in names(files)) {
    b <- files[[nm]]; if (is.character(b)) b <- charToRaw(enc2utf8(paste(b, collapse = "\n")))
    tmp <- tempfile(); con <- gzfile(tmp, "wb"); writeBin(b, con); close(con)
    z <- readBin(tmp, "raw", file.size(tmp)); unlink(tmp); n <- length(z)
    crc <- z[(n - 7):(n - 4)]; data <- z[11:(n - 8)]; name <- charToRaw(enc2utf8(nm))
    meta <- c(le(20, 2), le(2048, 2), le(8, 2), le(0, 2), le(33, 2), crc, le(length(data), 4), le(length(b), 4), le(length(name), 2), le(0, 2))
    loc <- c(as.raw(c(0x50, 0x4b, 3, 4)), meta, name, data)
    dir[[nm]] <- c(as.raw(c(0x50, 0x4b, 1, 2)), le(20, 2), meta, le(0, 2), le(0, 2), le(0, 2), le(0, 4), le(at, 4), name)
    body[[nm]] <- loc; at <- at + length(loc)
  }
  d <- unlist(dir, use.names = FALSE)
  writeBin(c(unlist(body, use.names = FALSE), d, as.raw(c(0x50, 0x4b, 5, 6)), le(0, 2), le(0, 2),
             le(length(files), 2), le(length(files), 2), le(length(d), 4), le(at, 4), le(0, 2)), path)
  invisible(path)
}

xml_esc <- function(s) {
  s <- enc2utf8(as.character(s)); s <- gsub("[\x01-\x08\x0b\x0c\x0e-\x1f]", "", s, perl = TRUE)
  gsub("\"", "&quot;", gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", s, fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE)
}
XML <- "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>"
col_letter <- function(i) { s <- ""; while (i > 0) { s <- paste0(LETTERS[(i - 1) %% 26 + 1], s); i <- (i - 1) %/% 26 }; s }

#' Write data frames to an Excel file
#' @param path Output file.
#' @param sheets Named list of data frames.
#' @return `path`, invisibly.
#' @export
write_xlsx <- function(path, sheets) {
  names(sheets) <- make.unique(substr(gsub("[]*?/:\\\\[]", " ", names(sheets)), 1, 28))
  k <- length(sheets); ids <- seq_len(k)
  sheet_xml <- function(d) {
    cl <- vapply(seq_along(d), col_letter, ""); n <- nrow(d)
    txt <- function(ref, v, s) paste0("<c r=\"", ref, "\"", s, " t=\"inlineStr\"><is><t xml:space=\"preserve\">", xml_esc(v), "</t></is></c>")
    head <- paste0("<row r=\"1\">", paste(txt(paste0(cl, 1), names(d), " s=\"1\""), collapse = ""), "</row>")
    cells <- vapply(seq_along(d), function(j) {
      v <- d[[j]]; ref <- paste0(cl[j], seq_len(n) + 1)
      if (!n) return(character())
      ifelse(is.na(v), "", if (is.numeric(v)) ifelse(is.finite(v), paste0("<c r=\"", ref, "\"><v>", format(v, digits = 15, trim = TRUE, scientific = FALSE), "</v></c>"), "")
             else txt(ref, v, ""))
    }, character(n))
    rows <- if (n) paste0("<row r=\"", seq_len(n) + 1, "\">", apply(matrix(cells, n), 1, paste, collapse = ""), "</row>") else ""
    w <- vapply(seq_along(d), function(j) min(60, max(8, nchar(c(names(d)[j], utils::head(format(d[[j]]), 200)))) + 2), 0)
    paste0(XML, "<worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><sheetViews><sheetView workbookViewId=\"0\"><pane ySplit=\"1\" topLeftCell=\"A2\" activePane=\"bottomLeft\" state=\"frozen\"/></sheetView></sheetViews><cols>",
      paste0("<col min=\"", seq_along(d), "\" max=\"", seq_along(d), "\" width=\"", w, "\" customWidth=\"1\"/>", collapse = ""),
      "</cols><sheetData>", head, paste(rows, collapse = ""), "</sheetData></worksheet>")
  }
  ns <- "http://schemas.openxmlformats.org/"
  f <- list(`[Content_Types].xml` = paste0(XML, "<Types xmlns=\"", ns, "package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/><Override PartName=\"/xl/workbook.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml\"/><Override PartName=\"/xl/styles.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.styles+xml\"/>",
      paste0("<Override PartName=\"/xl/worksheets/sheet", ids, ".xml\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml\"/>", collapse = ""), "</Types>"),
    `_rels/.rels` = paste0(XML, "<Relationships xmlns=\"", ns, "package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"", ns, "officeDocument/2006/relationships/officeDocument\" Target=\"xl/workbook.xml\"/></Relationships>"),
    `xl/workbook.xml` = paste0(XML, "<workbook xmlns=\"", ns, "spreadsheetml/2006/main\" xmlns:r=\"", ns, "officeDocument/2006/relationships\"><sheets>",
      paste0("<sheet name=\"", xml_esc(names(sheets)), "\" sheetId=\"", ids, "\" r:id=\"rId", ids, "\"/>", collapse = ""), "</sheets></workbook>"),
    `xl/_rels/workbook.xml.rels` = paste0(XML, "<Relationships xmlns=\"", ns, "package/2006/relationships\">",
      paste0("<Relationship Id=\"rId", ids, "\" Type=\"", ns, "officeDocument/2006/relationships/worksheet\" Target=\"worksheets/sheet", ids, ".xml\"/>", collapse = ""),
      "<Relationship Id=\"rId", k + 1, "\" Type=\"", ns, "officeDocument/2006/relationships/styles\" Target=\"styles.xml\"/></Relationships>"),
    `xl/styles.xml` = paste0(XML, "<styleSheet xmlns=\"", ns, "spreadsheetml/2006/main\"><fonts count=\"2\"><font><sz val=\"11\"/><name val=\"Calibri\"/></font><font><b/><sz val=\"11\"/><name val=\"Calibri\"/></font></fonts><fills count=\"2\"><fill><patternFill patternType=\"none\"/></fill><fill><patternFill patternType=\"gray125\"/></fill></fills><borders count=\"1\"><border/></borders><cellStyleXfs count=\"1\"><xf/></cellStyleXfs><cellXfs count=\"2\"><xf/><xf fontId=\"1\" applyFont=\"1\"/></cellXfs></styleSheet>"))
  for (i in ids) f[[paste0("xl/worksheets/sheet", i, ".xml")]] <- sheet_xml(sheets[[i]])
  write_zip(path, f)
}

#' Read one worksheet from an Excel file
#' @param path File.
#' @param sheet Sheet number, in workbook order.
#' @return Data frame of text columns. The first row holds the column names.
#' @export
read_xlsx <- function(path, sheet = 1) {
  dir <- tempfile("xlsx"); on.exit(unlink(dir, recursive = TRUE)); utils::unzip(path, exdir = dir)
  rd <- function(f) { f <- file.path(dir, f); if (!file.exists(f)) return(""); s <- readBin(f, "raw", file.size(f)); s <- rawToChar(s); Encoding(s) <- "UTF-8"; s }
  all_m <- function(p, s) regmatches(s, gregexpr(p, s, perl = TRUE))[[1]]
  attr_of <- function(tag, a) { m <- regmatches(tag, regexec(paste0("[ :]", a, "=\"([^\"]*)\""), tag)); vapply(m, function(z) if (length(z) > 1) z[2] else NA_character_, "") }
  un <- function(s) gsub("&amp;", "&", gsub("&apos;", "'", gsub("&quot;", "\"", gsub("&gt;", ">", gsub("&lt;", "<", gsub("&#10;", "\n", s)))))) 
  texts <- function(s) vapply(s, function(z) { z <- gsub("(?s)<rPh.*?</rPh>", "", z, perl = TRUE); paste(un(gsub("<[^>]+>", "", all_m("(?s)<t(?: [^>]*)?>.*?</t>", z))), collapse = "") }, "", USE.NAMES = FALSE)
  wb <- all_m("<sheet [^>]*>", rd("xl/workbook.xml"))
  if (!length(wb)) stop("This is not a readable .xlsx file.", call. = FALSE)
  if (sheet > length(wb)) stop("The workbook has only ", length(wb), " sheet(s).", call. = FALSE)
  rel <- all_m("<Relationship [^>]*>", rd("xl/_rels/workbook.xml.rels"))
  target <- attr_of(rel, "Target")[match(attr_of(wb[sheet], "id"), attr_of(rel, "Id"))]
  target <- if (startsWith(target, "/")) sub("^/", "", target) else file.path("xl", target)
  x <- rd(target); ss <- texts(all_m("(?s)<si>.*?</si>", rd("xl/sharedStrings.xml")))
  cells <- all_m("(?s)<c [^>]*?(?:/>|>.*?</c>)", x)
  cells <- cells[!grepl("^<c [^>]*/>$", cells)]
  if (!length(cells)) stop("The sheet is empty.", call. = FALSE)
  tag <- sub("(?s)>.*", ">", cells, perl = TRUE); ref <- attr_of(tag, "r"); ty <- attr_of(tag, "t")
  v <- un(ifelse(grepl("<v", cells), sub("(?s).*<v[^>]*>(.*?)</v>.*", "\\1", cells, perl = TRUE), NA))
  s <- ty %in% "s"; v[s] <- ss[as.integer(v[s]) + 1]
  s <- ty %in% "inlineStr"; v[s] <- texts(cells[s])
  v[ty %in% "e"] <- NA; b <- ty %in% "b"; v[b] <- c("FALSE", "TRUE")[as.integer(v[b]) + 1]
  num <- is.na(ty) | ty %in% "n"; w <- suppressWarnings(as.numeric(v[num]))
  v[num] <- ifelse(is.na(w), v[num], format_num(w))
  row <- as.integer(gsub("[A-Z]", "", ref))
  col <- vapply(strsplit(gsub("[0-9]", "", ref), ""), function(l) Reduce(function(a, b) a * 26 + b, match(l, LETTERS), 0), 0)
  row <- row - min(row) + 1
  m <- matrix(NA_character_, max(row), max(col)); m[cbind(row, col)] <- v
  use <- !is.na(m[1, ]) & nzchar(m[1, ]); d <- as.data.frame(m[-1, use, drop = FALSE])
  names(d) <- trimws(m[1, use]); d <- d[rowSums(!is.na(d) & d != "") > 0, , drop = FALSE]; rownames(d) <- NULL; d
}
# Excel stores 0.1 as 0.10000000000000001; 15 digits recovers what was typed.
format_num <- function(w) vapply(w, function(z) if (is.na(z)) NA_character_ else format(z, digits = 15, scientific = FALSE, trim = TRUE), "")

# ---- Word -------------------------------------------------------------------
w_run <- function(s, b = FALSE, size = NULL, color = NULL) paste0("<w:r><w:rPr>", if (b) "<w:b/>", if (!is.null(color)) paste0("<w:color w:val=\"", color, "\"/>"),
  if (!is.null(size)) paste0("<w:sz w:val=\"", size, "\"/>"), "</w:rPr><w:t xml:space=\"preserve\">", xml_esc(s), "</w:t></w:r>")
w_p <- function(s, style = NULL) paste0("<w:p>", if (!is.null(style)) paste0("<w:pPr><w:pStyle w:val=\"", style, "\"/></w:pPr>"), w_run(s), "</w:p>")
w_table <- function(d, digits = 2) {
  names(d) <- gsub("([A-Za-z])\\.([A-Za-z])", "\\1 \\2", names(d))
  if (!nrow(d)) return(w_p("None."))
  d[] <- lapply(d, function(v) { s <- if (is.numeric(v)) ifelse(v == round(v), format(round(v), trim = TRUE), format(round(v, digits), nsmall = digits, trim = TRUE)) else as.character(v); s[is.na(v) | is.infinite(suppressWarnings(as.numeric(v)))] <- ""; s })
  len <- vapply(seq_along(d), function(j) min(40, max(nchar(c(names(d)[j], d[[j]])), 4)), 0); w <- round(len / sum(len) * 9360)
  cell <- function(s, w, b) paste0("<w:tc><w:tcPr><w:tcW w:w=\"", w, "\" w:type=\"dxa\"/>", if (b) "<w:shd w:val=\"clear\" w:fill=\"E8EEF4\"/>", "</w:tcPr><w:p><w:pPr><w:spacing w:after=\"0\"/><w:rPr><w:sz w:val=\"18\"/></w:rPr></w:pPr>", w_run(s, b, 18), "</w:p></w:tc>")
  bd <- paste0("<w:", c("top", "left", "bottom", "right", "insideH", "insideV"), " w:val=\"single\" w:sz=\"4\" w:color=\"BFC8D2\"/>", collapse = "")
  rows <- apply(as.matrix(d), 1, function(r) paste0("<w:tr><w:trPr><w:cantSplit/></w:trPr>", paste0(cell(r, w, FALSE), collapse = ""), "</w:tr>"))
  paste0("<w:tbl><w:tblPr><w:tblW w:w=\"9360\" w:type=\"dxa\"/><w:tblBorders>", bd, "</w:tblBorders><w:tblLayout w:type=\"fixed\"/><w:tblCellMar><w:left w:w=\"80\" w:type=\"dxa\"/><w:right w:w=\"80\" w:type=\"dxa\"/></w:tblCellMar></w:tblPr><w:tblGrid>",
    paste0("<w:gridCol w:w=\"", w, "\"/>", collapse = ""), "</w:tblGrid><w:tr><w:trPr><w:cantSplit/><w:tblHeader/></w:trPr>",
    paste0(cell(names(d), w, TRUE), collapse = ""), "</w:tr>", paste(rows, collapse = ""), "</w:tbl>", w_p(""))
}
w_image <- function(id, alt, cx = 5943600, cy = 2971800) paste0("<w:p><w:r><w:drawing><wp:inline><wp:extent cx=\"", cx, "\" cy=\"", cy, "\"/><wp:docPr id=\"", id, "\" name=\"Figure ", id, "\" descr=\"", xml_esc(alt),
  "\"/><a:graphic xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\"><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/picture\"><pic:pic xmlns:pic=\"http://schemas.openxmlformats.org/drawingml/2006/picture\"><pic:nvPicPr><pic:cNvPr id=\"", id, "\" name=\"f\"/><pic:cNvPicPr/></pic:nvPicPr><pic:blipFill><a:blip r:embed=\"img", id,
  "\"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill><pic:spPr><a:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"", cx, "\" cy=\"", cy, "\"/></a:xfrm><a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom></pic:spPr></pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>")

write_docx <- function(path, body, images = list()) {
  n <- "http://schemas.openxmlformats.org/"; k <- seq_along(images)
  sty <- function(id, name, sz, color, before) paste0("<w:style w:type=\"paragraph\" w:styleId=\"", id, "\"><w:name w:val=\"", name, "\"/><w:basedOn w:val=\"Normal\"/><w:next w:val=\"Normal\"/><w:qFormat/><w:pPr><w:keepNext/><w:spacing w:before=\"", before, "\" w:after=\"100\"/>", if (id != "Title") paste0("<w:outlineLvl w:val=\"", as.integer(sub("Heading", "", id)) - 1, "\"/>"), "</w:pPr><w:rPr><w:b/><w:color w:val=\"", color, "\"/><w:sz w:val=\"", sz, "\"/></w:rPr></w:style>")
  f <- list(`[Content_Types].xml` = paste0(XML, "<Types xmlns=\"", n, "package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/><Default Extension=\"png\" ContentType=\"image/png\"/><Override PartName=\"/word/document.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml\"/><Override PartName=\"/word/styles.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml\"/></Types>"),
    `_rels/.rels` = paste0(XML, "<Relationships xmlns=\"", n, "package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"", n, "officeDocument/2006/relationships/officeDocument\" Target=\"word/document.xml\"/></Relationships>"),
    `word/_rels/document.xml.rels` = paste0(XML, "<Relationships xmlns=\"", n, "package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"", n, "officeDocument/2006/relationships/styles\" Target=\"styles.xml\"/>",
      if (length(k)) paste0("<Relationship Id=\"img", k, "\" Type=\"", n, "officeDocument/2006/relationships/image\" Target=\"media/image", k, ".png\"/>", collapse = ""), "</Relationships>"),
    `word/styles.xml` = paste0(XML, "<w:styles xmlns:w=\"", n, "wordprocessingml/2006/main\"><w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii=\"Calibri\" w:hAnsi=\"Calibri\"/><w:sz w:val=\"22\"/></w:rPr></w:rPrDefault><w:pPrDefault><w:pPr><w:spacing w:after=\"120\"/></w:pPr></w:pPrDefault></w:docDefaults><w:style w:type=\"paragraph\" w:default=\"1\" w:styleId=\"Normal\"><w:name w:val=\"Normal\"/></w:style>",
      sty("Title", "Title", 40, "1F3A54", 0), sty("Heading1", "heading 1", 28, "1F3A54", 280), sty("Heading2", "heading 2", 24, "33566F", 200), "</w:styles>"),
    `word/document.xml` = paste0(XML, "<w:document xmlns:w=\"", n, "wordprocessingml/2006/main\" xmlns:r=\"", n, "officeDocument/2006/relationships\" xmlns:wp=\"", n, "drawingml/2006/wordprocessingDrawing\"><w:body>", paste(body, collapse = ""),
      "<w:sectPr><w:pgSz w:w=\"12240\" w:h=\"15840\"/><w:pgMar w:top=\"1440\" w:right=\"1440\" w:bottom=\"1440\" w:left=\"1440\" w:header=\"720\" w:footer=\"720\" w:gutter=\"0\"/></w:sectPr></w:body></w:document>"))
  for (i in k) f[[paste0("word/media/image", i, ".png")]] <- images[[i]]
  write_zip(path, f)
}
