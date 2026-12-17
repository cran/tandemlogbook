#' Read a SAS log into a table
#'
#' Returns one row per log line, classified by type, with the SAS step it
#' belongs to and the SAS program line it refers to.
#'
#' @param x Path to a `.log` file, the log text itself (a single string
#'   containing a newline), a character vector of lines (each element is one
#'   line, including trailing empty ones) or a connection.
#' @param encoding Encoding of the file. Undecodable bytes are replaced with
#'   U+FFFD; reading never fails on encoding.
#' @return A data frame with columns `line`, `type`, `code`, `macro`, `step`,
#'   `step_name`, `src_line`, `msg` and `text`. `type` is one of `ERROR`,
#'   `WARNING`, `NOTE`, `INFO`, `SOURCE`, `MPRINT`, `MLOGIC`, `SYMBOLGEN`,
#'   `PAGE`, `BLANK` or `TEXT`. The full rules are in `spec/SPEC.md` in the
#'   source repository.
#' @examples
#' log <- read_log(system.file("extdata", "example.log", package = "tandemlogbook"))
#' head(log)
#' table(log$type)
#' @export
read_log <- function(x, encoding = "UTF-8") {
  .lb_parse_lines(.lb_read_text(x, encoding))
}

#' List the issues in a SAS log
#'
#' Returns one row per message: every `ERROR` and `WARNING`, plus (with
#' `notes = TRUE`) every `NOTE` or `INFO` that matches a notable-NOTE rule
#' from [note_rules()].
#'
#' @param x A data frame from [read_log()], a path to a log file, or log text.
#' @param notes Include notable NOTE and INFO messages.
#' @param encoding Used when `x` is a path.
#' @return A data frame with columns `line`, `type`, `code`, `rule`, `step`,
#'   `step_name`, `src_line` and `text` (all lines of the message joined by a
#'   space).
#' @examples
#' log_issues(system.file("extdata", "example.log", package = "tandemlogbook"))
#' @export
log_issues <- function(x, notes = TRUE, encoding = "UTF-8") {
  if (is.data.frame(x)) {
    missing <- setdiff(.lb_columns, names(x))
    if (length(missing)) {
      stop("not a read_log() table; missing columns: ",
           paste(missing, collapse = ", "), call. = FALSE)
    }
    df <- as.data.frame(x)
  } else {
    df <- read_log(x, encoding = encoding)
  }
  .lb_issues(df, notes = notes)
}

#' Notable-NOTE rules
#'
#' The rules [log_issues()] uses to pick out NOTE and INFO messages worth a
#' look (adapted from the PharmaForest saslogchecker keywords).
#'
#' @return A data frame with columns `id`, `pattern` (a regular expression)
#'   and `description`.
#' @examples
#' note_rules()
#' @export
note_rules <- function() {
  path <- system.file("extdata", "note_rules.csv", package = utils::packageName())
  utils::read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")
}

.lb_read_text <- function(x, encoding) {
  if (inherits(x, "connection")) {
    return(.lb_join_lines(readLines(x, warn = FALSE, encoding = encoding)))
  }
  if (!is.character(x)) stop("`x` must be a path or character vector", call. = FALSE)
  if (anyNA(x)) stop("`x` must not contain NA", call. = FALSE)
  if (length(x) == 1L && !grepl("\n", x, fixed = TRUE) && file.exists(x)) {
    if (dir.exists(x)) stop("`x` is a directory, not a log file: ", x, call. = FALSE)
    bytes <- readBin(x, "raw", n = file.info(x)$size)
    return(.lb_decode(bytes, encoding))
  }
  if (length(x) == 1L) return(enc2utf8(x))  # log text
  .lb_join_lines(enc2utf8(x))
}

# Decode raw file bytes to UTF-8 text (spec section 1). The bytes are decoded
# as they are, so encodings with NUL bytes (UTF-16) work; NUL characters are
# dropped from the result, as R strings cannot hold them. Each undecodable
# byte becomes one U+FFFD. Bytes a windows-125x code page leaves undefined are
# undecodable too (Windows' iconv maps them to C1 controls, which no defined
# byte of those code pages decodes to).
.lb_decode <- function(bytes, encoding) {
  out <- iconv(list(bytes), from = encoding, to = "UTF-8", sub = "\ufffd",
               toRaw = TRUE)[[1]]
  if (is.null(out)) {
    out <- iconv(list(bytes), from = encoding, to = "UTF-8", sub = "?", toRaw = TRUE)[[1]]
  }
  if (is.null(out)) stop("cannot decode the file from encoding ", encoding, call. = FALSE)
  text <- rawToChar(out[out != as.raw(0)])
  Encoding(text) <- "UTF-8"
  if (grepl("^(cp|windows-?|ms-?)125[0-8]$", encoding, ignore.case = TRUE)) {
    text <- gsub("[\\x{80}-\\x{9f}]", "\ufffd", text, perl = TRUE)
  }
  text
}

# Each element is one line: end every line with "\n", so trailing empty lines
# survive the split (a final "\n" never makes a line of its own).
.lb_join_lines <- function(lines) {
  if (!length(lines)) return("")
  paste0(lines, "\n", collapse = "")
}
