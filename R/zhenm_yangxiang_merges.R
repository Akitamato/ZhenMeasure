# Read only merge references. Worksheet cell XML can be hundreds of MB, so
# discard sheetData while streaming instead of building its full XML tree.
.yx_sheet_merges <- function(file) {
  parts <- utils::unzip(file, list = TRUE)
  xml_part <- function(name) {
    con <- unz(file, name, "rb")
    on.exit(close(con))
    xml2::read_xml(readBin(con, "raw", n = parts$Length[match(name, parts$Name)]))
  }
  book <- xml_part("xl/workbook.xml")
  sheet <- xml2::xml_find_first(book, "//*[local-name()='sheets']/*[local-name()='sheet'][1]")
  attrs <- xml2::xml_attrs(sheet)
  rid <- unname(attrs[grepl("(^|:)id$", names(attrs))])
  rels <- xml2::xml_find_all(xml_part("xl/_rels/workbook.xml.rels"), "//*[local-name()='Relationship']")
  target <- xml2::xml_attr(rels[xml2::xml_attr(rels, "Id") %in% rid], "Target")
  if (length(target) != 1L) stop("Cannot resolve the first worksheet in ", basename(file))
  name <- if (startsWith(target, "/")) substring(target, 2L) else paste0("xl/", target)
  con <- unz(file, name, "rb")
  on.exit(close(con))
  marker <- charToRaw("mergeCells")
  carry <- raw()
  chunks <- list()
  repeat {
    chunk <- readBin(con, "raw", n = 1024L * 1024L)
    if (!length(chunk)) break
    if (length(chunks)) {
      chunks[[length(chunks) + 1L]] <- chunk
    } else {
      buf <- c(carry, chunk)
      start <- grepRaw(marker, buf, fixed = TRUE)
      if (length(start)) {
        chunks[[1L]] <- buf[max(1L, start - 64L):length(buf)]
      } else {
        carry <- utils::tail(buf, 80L)
      }
    }
  }
  if (!length(chunks)) return(character())
  text <- rawToChar(do.call(c, chunks))
  # OOXML merge refs are ASCII rectangular A1 references.
  pattern <- "<(?:[[:alnum:]_.-]+:)?mergeCell\\s+[^>]*?\\bref\\s*=\\s*[\"']([A-Z]+[0-9]+:[A-Z]+[0-9]+)[\"']"
  hits <- regmatches(text, gregexpr(pattern, text, perl = TRUE, useBytes = TRUE))[[1L]]
  sub(pattern, "\\1", hits, perl = TRUE, useBytes = TRUE)
}

.yx_fill_merged_clocks <- function(raw, cols, ids, file, header_skip) {
  cols <- unique(cols[vapply(cols, function(k) anyNA(raw[[k]]), logical(1))])
  if (!length(cols)) return(invisible(NULL))
  ranges <- .yx_sheet_merges(file)
  if (!length(ranges)) return(invisible(NULL))
  ends <- data.table::tstrsplit(ranges, ":", fixed = TRUE)
  left <- sub("[0-9]+$", "", ends[[1L]])
  right <- sub("[0-9]+$", "", ends[[2L]])
  first <- as.integer(sub("^[A-Z]+", "", ends[[1L]])) - header_skip - 1L
  last <- as.integer(sub("^[A-Z]+", "", ends[[2L]])) - header_skip - 1L
  excel_col <- function(i) {
    s <- ""
    while (i > 0L) {
      s <- paste0(LETTERS[(i - 1L) %% 26L + 1L], s)
      i <- (i - 1L) %/% 26L
    }
    s
  }
  for (k in cols) {
    letter <- excel_col(match(k, names(raw)))
    for (j in which(left == letter & right == letter & first >= 1L & first < last & first <= nrow(raw))) {
      a <- first[j]
      rows <- seq.int(a + 1L, min(last[j], nrow(raw)))
      rows <- rows[!is.na(ids[rows]) & ids[rows] == ids[a] & is.na(raw[[k]][rows])]
      if (length(rows) && !is.na(ids[a]) && !is.na(raw[[k]][a])) data.table::set(raw, rows, k, raw[[k]][a])
    }
  }
  invisible(NULL)
}
