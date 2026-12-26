# The one reader of CSV files: for the Screaming Frog functions, the command
# line and the Explorer. `utils::read.csv()` goes on where a file is broken, and
# the scores of what is left look complete. This reader checks the whole file
# first and stops at the first line it can't take as written.

#' Read columns of a CSV file, all of its rows or none
#'
#' The file is UTF-8, with or without a byte-order mark and whatever the locale.
#' Every row has as many cells as the header. A cell with a comma, a quotation
#' mark or a line break is in quotation marks, and a quotation mark inside it is
#' doubled (RFC 4180). Blank lines don't count.
#' @param path The file.
#' @param what What the file is, for the error messages.
#' @param pick A function of the column names that returns the names of the
#'   columns to read. It can stop when one is missing.
#' @param pages The same for the columns that hold page names, which can't have
#'   a line break in them.
#' @param name What to call the file in the error messages.
#' @return A list: `table`, a data frame of character columns marked as UTF-8,
#'   with `NA` for the cell `NA` and `""` for a blank one; and `header`, every
#'   column name.
#' @keywords internal
#' @noRd
.read_csv_file <- function(path, what, pick = identity,
                           pages = function(header) NULL, name = path) {
  fail <- function(...) {
    stop("cannot read ", what, " '", name, "': ", ..., call. = FALSE)
  }
  if (!file.exists(path) || dir.exists(path)) {
    fail("no such file.")
  }
  rows <- .check_csv_file(path, fail)
  header <- .scan_csv(text = rows$header, what = "")
  wanted <- unique(pick(header))

  cells <- rep(list(NULL), length(header))
  cells[match(wanted, header)] <- list("")
  con <- .open_csv(path)
  on.exit(close(con))
  table <- .scan_csv(
    file = con, what = cells, skip = rows$header_end, na.strings = "NA",
    multi.line = FALSE
  )[match(wanted, header)]
  if (any(lengths(table) != length(rows$starts))) {
    fail("R finds other rows in it than there are.")
  }
  names(table) <- wanted
  table <- list2DF(table)

  for (column in intersect(pages(header), wanted)) {
    broken <- grep("[\r\n]", table[[column]], useBytes = TRUE)
    if (length(broken) > 0L) {
      fail(
        "the ", column, " cell in the row on line ", rows$starts[broken[1L]],
        " has a line break in it."
      )
    }
  }
  list(table = table, header = header)
}

#' Open a CSV file for reading, compressed or not, without any conversion.
#' @keywords internal
#' @noRd
.open_csv <- function(path) {
  gzfile(path, "rb", encoding = "native.enc")
}

#' Call `scan()` with the settings for a CSV file.
#' @keywords internal
#' @noRd
.scan_csv <- function(..., na.strings = character(0)) {
  scan(
    ...,
    sep = ",", quote = "\"", na.strings = na.strings, quiet = TRUE,
    comment.char = "", encoding = "UTF-8"
  )
}

#' Check that every row of a CSV file can be read as written
#'
#' Takes the lines in parts, so that a large file needs little memory.
#' @param fail A function that stops with the text it gets.
#' @param n The number of lines in a part.
#' @return A list: `header`, the lines of the first row; `header_end`, the
#'   number of its last line; and `starts`, for every other row the number of
#'   its first line.
#' @keywords internal
#' @noRd
.check_csv_file <- function(path, fail, n = 1e5L) {
  not_utf8 <- paste0(
    "is not UTF-8 text. Save the file as UTF-8, which Excel calls ",
    "\"CSV UTF-8\"."
  )
  if (.has_nul_byte(path)) {
    fail("it ", not_utf8)
  }
  con <- .open_csv(path)
  on.exit(close(con))
  top <- NULL
  parts <- list()
  open <- 0L
  done <- 0L
  next_lines <- function() readLines(con, n, warn = FALSE, encoding = "UTF-8")
  while (length(lines <- next_lines()) > 0L) {
    wrong <- which(!validUTF8(lines))
    if (length(wrong) > 0L) {
      fail("line ", done + wrong[1L], " ", not_utf8)
    }
    if (is.null(top)) {
      lines[1L] <- .drop_byte_order_mark(lines[1L])
      top <- lines
    }
    part <- .csv_line_shapes(lines, open, done, fail)
    parts <- c(parts, list(part$shapes))
    open <- part$open
    done <- done + length(lines)
  }
  if (open > 0L) {
    fail("a quotation mark opens on line ", open, " and never closes.")
  }
  rows <- .csv_row_shapes(do.call(rbind, parts), fail)
  list(
    header = top[rows$start[1L]:rows$end[1L]], header_end = rows$end[1L],
    starts = rows$start[-1L]
  )
}

#' Does a file hold a byte that no text has, as UTF-16 files do?
#' @keywords internal
#' @noRd
.has_nul_byte <- function(path) {
  con <- .open_csv(path)
  on.exit(close(con))
  while (length(bytes <- readBin(con, "raw", 1e7L)) > 0L) {
    if (length(grepRaw(as.raw(0L), bytes, fixed = TRUE)) > 0L) {
      return(TRUE)
    }
  }
  FALSE
}

#' Remove the mark that some programs put in front of a UTF-8 file.
#' @keywords internal
#' @noRd
.drop_byte_order_mark <- function(line) {
  bytes <- charToRaw(line)
  if (identical(utils::head(bytes, 3L), as.raw(c(0xef, 0xbb, 0xbf)))) {
    line <- rawToChar(bytes[-(1:3)])
    Encoding(line) <- "UTF-8"
  }
  line
}

#' Count the commas between the cells in each line of a CSV file
#'
#' Whether a line begins inside a quoted cell follows from the number of
#' quotation marks before it. With the marks a cell lacks on this line filled
#' in, every quoted cell is a whole one, and none is left without those.
#' @param lines Some lines.
#' @param open The number of the line on which the cell opened that the first
#'   of `lines` goes on with, 0 without one.
#' @param done The number of lines before these.
#' @return A list: `shapes`, a data frame with a row for each line: its number
#'   (`line`), the number of `commas`, and whether it `begins` a row and is
#'   `blank`; and `open`, as the next lines need it.
#' @keywords internal
#' @noRd
.csv_line_shapes <- function(lines, open, done, fail) {
  count <- function(what, x) {
    nchar(x, "bytes") -
      nchar(gsub(what, "", x, fixed = TRUE, useBytes = TRUE), "bytes")
  }
  line <- done + seq_along(lines)
  quoted <- grepl("\"", lines, fixed = TRUE, useBytes = TRUE)
  marks <- integer(length(lines))
  marks[quoted] <- count("\"", lines[quoted])
  goes_on <- (cumsum(marks) + (open > 0L)) %% 2L == 1L
  inside <- c(open > 0L, goes_on[-length(goes_on)])

  look <- which(quoted | inside)
  whole <- paste0(
    ifelse(inside[look], "\"", ""), lines[look],
    ifelse(goes_on[look], "\"", "")
  )
  rest <- gsub(
    "(^|,)[ \t]*\"(?:[^\"]++|\"\")*+\"[ \t]*(?=,|$)", "\\1", whole,
    perl = TRUE, useBytes = TRUE
  )
  lines[look] <- rest
  commas <- count(",", lines)
  # Behind a comma, it is another cell that goes on.
  opened <- cummax(ifelse(goes_on & (!inside | commas > 0L), line, open))
  odd <- grep("\"", rest, fixed = TRUE, useBytes = TRUE)
  if (length(odd) > 0L) {
    at <- look[odd[1L]]
    fail(
      "the quotation marks on line ",
      if (inside[at]) paste(opened[at], "to line "), line[at],
      " don't enclose whole cells. A cell with a comma or a quotation mark ",
      "needs them around it, and doubled inside it."
    )
  }
  list(
    shapes = data.frame(
      line = line, commas = commas, begins = !inside,
      blank = !inside & !quoted & !nzchar(lines)
    ),
    open = if (goes_on[length(goes_on)]) opened[length(opened)] else 0L
  )
}

#' Put the lines of a CSV file together to rows, and compare their cells
#' @param shapes The `shapes` of every line, from `.csv_line_shapes()`.
#' @return A list of the first and the last line of every row, `start` and
#'   `end`.
#' @keywords internal
#' @noRd
.csv_row_shapes <- function(shapes, fail) {
  if (is.null(shapes) || all(shapes$blank)) {
    fail("it is empty.")
  }
  shapes <- shapes[!shapes$blank, , drop = FALSE]
  begins <- which(shapes$begins)
  ends <- c(begins[-1L] - 1L, nrow(shapes))
  before <- c(0, cumsum(as.numeric(shapes$commas)))
  cells <- before[ends + 1L] - before[begins] + 1
  odd <- which(cells != cells[1L])
  if (length(odd) > 0L) {
    fail(
      "line ", shapes$line[begins[odd[1L]]], " has ", cells[odd[1L]],
      if (cells[odd[1L]] == 1) " cell" else " cells", " and the header ",
      cells[1L], if (length(odd) > 1L) {
        paste0(", and ", length(odd) - 1L, " more lines differ too")
      }, ". A cell with a comma needs quotation marks around it."
    )
  }
  list(start = shapes$line[begins], end = shapes$line[ends])
}

#' Take a blank cell for a missing one
#'
#' `utils::read.csv()` gives `""` for a blank cell, and no page has that name.
#' @return `x` as characters, with `NA` where there is nothing but space.
#' @keywords internal
#' @noRd
.blank_as_na <- function(x) {
  x <- as.character(x)
  x[grepl("^[ \t\r\n]*$", x, perl = TRUE, useBytes = TRUE)] <- NA
  x
}
