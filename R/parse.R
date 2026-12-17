# Line classifier. Mirrors python/src/tandemlogbook/_parse.py; both follow
# spec/SPEC.md and are tested against spec/fixtures/. Python walks the lines
# one by one; this version works on whole columns (vectorised regular
# expressions) and loops only where state carries from line to line (open
# messages, open comments, macro definitions, steps), with scalar work only.

.lb_columns <- c("line", "type", "code", "macro", "step", "step_name",
                 "src_line", "msg", "text")
.lb_issue_columns <- c("line", "type", "code", "rule", "step", "step_name",
                       "src_line", "text")

.lb_rx <- list(
  page_first = "^\\d+ {20,}\\S",
  page_dated = "^\\d+ {20,}.*\\d{1,2}:\\d{2} \\w+, \\w+ \\d{1,2}, \\d{4}$",
  msg        = "^(ERROR|WARNING|NOTE|INFO)(?: (\\d+-\\d+))?: ?(.*)$",
  hyphen     = "^(ERROR|WARNING|NOTE|INFO)- ?(.*)$",
  macro_line = "^(MPRINT|MLOGIC)\\(([^)]*)\\): ?(.*)$",
  symbolgen  = "^SYMBOLGEN: ?(.*)$",
  marker     = "^\\s+(_+|\\d+(\\s+\\d+)*)$",
  step_end   = "^(.+ statement|PROCEDURE \\S+|The SAS System) used\\b",
  macro_def  = "(?i)^\\s*%macro\\b",
  macro_end  = "(?i)%mend\\b",
  data       = "(?i)^\\s*data(\\s|$)",
  proc       = "(?i)^\\s*proc\\s+(\\w+)"
)

.lb_split_lines <- function(text) {
  text <- sub("^\ufeff", "", text)
  if (!nzchar(text)) return(list(lines = character(), ff = logical()))
  parts <- strsplit(text, "\n", fixed = TRUE)[[1]]
  parts <- sub("\r$", "", parts)
  ff <- startsWith(parts, "\f")
  list(lines = gsub("\f", "", parts, fixed = TRUE), ff = ff)
}

# Capture groups of a perl regex for every element of `x`: a character matrix
# with one row per element and one column per group, NA where the element does
# not match. Only the elements where `cand` is TRUE are tried (a cheap
# pre-filter; elements outside it never match).
.lb_groups <- function(rx, x, ngroups, cand = rep(TRUE, length(x))) {
  out <- matrix(NA_character_, length(x), ngroups)
  idx <- which(cand)
  if (!length(idx)) return(out)
  m <- regmatches(x[idx], regexec(rx, x[idx], perl = TRUE))
  hit <- lengths(m) > 0L
  if (any(hit)) {
    g <- matrix(unlist(m[hit], use.names = FALSE), ncol = ngroups + 1L, byrow = TRUE)
    out[idx[hit], ] <- g[, -1L, drop = FALSE]
  }
  out
}

# Remove block comments from one piece of code, given whether a comment is
# open at its start. Returns list(code, open).
.lb_strip1 <- function(code, open) {
  out <- character()
  repeat {
    if (open) {
      j <- regexpr("*/", code, fixed = TRUE)
      if (j < 0L) return(list(code = paste(out, collapse = ""), open = TRUE))
      open <- FALSE
      code <- substr(code, j + 2L, nchar(code))
    } else {
      j <- regexpr("/*", code, fixed = TRUE)
      if (j < 0L) return(list(code = paste(c(out, code), collapse = ""), open = FALSE))
      out <- c(out, substr(code, 1L, j - 1L), " ")
      open <- TRUE
      code <- substr(code, j + 2L, nchar(code))
    }
  }
}

# Remove block comments from consecutive lines of one kind (SOURCE or MPRINT);
# an unclosed comment carries over to the next element (spec section 5).
.lb_strip_comments <- function(code) {
  has_open <- grepl("/*", code, fixed = TRUE)
  if (!any(has_open)) return(code)
  has_close <- grepl("*/", code, fixed = TRUE)
  open <- FALSE
  for (k in seq_along(code)) {
    if (open) {
      if (!has_close[[k]]) {
        code[[k]] <- ""
        next
      }
    } else if (!has_open[[k]]) {
      next
    }
    r <- .lb_strip1(code[[k]], open)
    code[[k]] <- r$code
    open <- r$open
  }
  code
}

# Step starts (spec section 5) for the scanned lines `at` (line numbers, in
# order) with comment-free `code`; `cont` marks "!" continuation lines.
# Returns, per line of an n-line log, the number of steps the line starts and
# the name of the last one.
.lb_step_starts <- function(code, cont, at, n) {
  nstart <- integer(n)
  last <- rep(NA_character_, n)
  if (!length(code)) return(list(n = nstart, name = last))
  segs <- strsplit(code, ";", fixed = TRUE)
  len <- lengths(segs)
  seg <- unlist(segs, use.names = FALSE)
  line <- rep(at, len)
  # The first segment of a "!" line continues the previous statement.
  keep <- !(sequence(len) == 1L & rep(cont, len))
  seg <- seg[keep]
  line <- line[keep]
  is_def <- grepl(.lb_rx$macro_def, seg, perl = TRUE)
  is_end <- !is_def & grepl(.lb_rx$macro_end, seg, perl = TRUE)
  # Segments inside a macro definition never start a step.
  outside <- !is_def & !is_end
  if (any(is_def)) {
    depth <- 0L
    for (k in seq_along(seg)) {
      if (is_def[[k]]) {
        depth <- depth + 1L
      } else if (is_end[[k]]) {
        depth <- max(0L, depth - 1L)
      } else if (depth > 0L) {
        outside[[k]] <- FALSE
      }
    }
  }
  is_data <- outside & grepl(.lb_rx$data, seg, perl = TRUE)
  proc <- .lb_groups(.lb_rx$proc, seg, 1L, outside & !is_data)[, 1L]
  start <- is_data | !is.na(proc)
  if (!any(start)) return(list(n = nstart, name = last))
  name <- ifelse(is_data, "DATA", paste("PROC", toupper(proc)))[start]
  nstart <- tabulate(line[start], nbins = n)
  last[line[start]] <- name  # with repeated lines, the last assignment wins
  list(n = nstart, name = last)
}

# Line kinds, in the order of spec section 3.
.LB_BLANK <- 1L; .LB_PAGE <- 2L; .LB_MSG <- 3L; .LB_HYPHEN <- 4L; .LB_CONT <- 5L
.LB_SOURCE <- 6L; .LB_MACRO <- 7L; .LB_SYMBOLGEN <- 8L; .LB_TEXT <- 9L

.lb_parse_lines <- function(text) {
  sp <- .lb_split_lines(text)
  raw <- sp$lines
  n <- length(raw)
  seq_n <- seq_len(n)

  # Per-line facts that do not depend on other lines, all lines at once.
  s <- sub("\\s+$", "", raw, perl = TRUE)
  c1 <- substr(s, 1L, 1L)
  page <- sp$ff | grepl(.lb_rx$page_dated, s, perl = TRUE)
  if (n) page[[1L]] <- page[[1L]] || grepl(.lb_rx$page_first, s[[1L]], perl = TRUE)
  kw <- c1 %in% c("E", "W", "N", "I")
  mg <- .lb_groups(.lb_rx$msg, s, 3L, kw)       # keyword, code, text
  hy <- .lb_groups(.lb_rx$hyphen, s, 2L, kw)    # keyword, text
  mc <- .lb_groups(.lb_rx$macro_line, s, 3L, c1 == "M")  # type, macro, text
  sy <- .lb_groups(.lb_rx$symbolgen, s, 1L, c1 == "S")   # text
  cont_ok <- c1 %in% c(" ", "\t")
  cont_ok[cont_ok] <- !grepl(.lb_rx$marker, s[cont_ok], perl = TRUE)
  nc <- nchar(raw)
  c10 <- substr(raw, 10L, 10L)
  is_src <- nc >= 10L & c10 %in% c(" ", "!") & substr(raw, 11L, 11L) %in% c(" ", "+", "")
  is_src[is_src] <- grepl("^\\d+ *$", substr(raw[is_src], 1L, 9L), perl = TRUE)

  # Rules 1-4 and 6-9 need only the line itself; rule 5 (continuation) needs
  # the open message, which the loop below tracks.
  kind <- rep(.LB_TEXT, n)
  kind[!is.na(sy[, 1L])] <- .LB_SYMBOLGEN
  kind[!is.na(mc[, 1L])] <- .LB_MACRO
  kind[is_src] <- .LB_SOURCE
  kind[!is.na(hy[, 1L])] <- .LB_HYPHEN
  kind[!is.na(mg[, 1L])] <- .LB_MSG
  kind[page] <- .LB_PAGE
  kind[!nzchar(s)] <- .LB_BLANK
  mg_code <- mg[, 2L]
  mg_code[!is.na(mg_code) & !nzchar(mg_code)] <- NA_character_

  # Messages: the only line-to-line state of the classification.
  type <- rep(NA_character_, n); code <- rep(NA_character_, n); msg <- rep(NA_integer_, n)
  open_type <- NA_character_; open_code <- NA_character_; open_msg <- NA_integer_
  in_msg <- which(kind %in% c(.LB_MSG, .LB_HYPHEN) | cont_ok)
  prev <- 0L
  for (i in in_msg) {
    # A line between the previous candidate and this one closed any message.
    if (i != prev + 1L) open_msg <- NA_integer_
    prev <- i
    k <- kind[[i]]
    if (k == .LB_MSG) {
      open_type <- mg[[i, 1L]]; open_code <- mg_code[[i]]; open_msg <- i
    } else if (k == .LB_HYPHEN) {
      if (is.na(open_msg)) {
        open_type <- hy[[i, 1L]]; open_code <- NA_character_; open_msg <- i
      }
    } else if (cont_ok[[i]] && k > .LB_HYPHEN && !is.na(open_msg)) {
      kind[[i]] <- .LB_CONT
    } else {
      open_msg <- NA_integer_
      next
    }
    type[[i]] <- open_type; code[[i]] <- open_code; msg[[i]] <- open_msg
  }

  # Columns by kind.
  txt <- s
  macro <- rep(NA_character_, n)
  w <- kind == .LB_BLANK; type[w] <- "BLANK"; txt[w] <- ""
  w <- kind == .LB_PAGE; type[w] <- "PAGE"; txt[w] <- sub("^\\d* *", "", s[w], perl = TRUE)
  w <- kind == .LB_MSG; txt[w] <- mg[w, 3L]
  w <- kind == .LB_HYPHEN; txt[w] <- hy[w, 2L]
  w <- kind == .LB_CONT; txt[w] <- sub("^\\s+", "", s[w], perl = TRUE)
  w_src <- kind == .LB_SOURCE
  src_code <- substr(raw[w_src], 12L, nc[w_src])
  type[w_src] <- "SOURCE"; txt[w_src] <- sub("\\s+$", "", src_code, perl = TRUE)
  w <- kind == .LB_MACRO
  type[w] <- mc[w, 1L]; macro[w] <- mc[w, 2L]; txt[w] <- sub("^\\s+", "", mc[w, 3L], perl = TRUE)
  w <- kind == .LB_SYMBOLGEN; type[w] <- "SYMBOLGEN"; txt[w] <- sub("^\\s+", "", sy[w, 1L], perl = TRUE)
  type[kind == .LB_TEXT] <- "TEXT"

  # src_line: the number of the latest SOURCE line.
  num <- rep(NA_integer_, n)
  num[w_src] <- as.integer(substr(raw[w_src], 1L, 9L))
  last_src <- cummax(ifelse(w_src, seq_n, 0L))
  src <- rep(NA_integer_, n)
  src[last_src > 0L] <- num[last_src[last_src > 0L]]

  # Steps (spec section 5). Comments are removed per kind of line, in order.
  w_mp <- kind == .LB_MACRO & type == "MPRINT"
  scan_code <- character(n)
  scan_code[w_src] <- .lb_strip_comments(src_code)
  scan_code[w_mp] <- .lb_strip_comments(mc[w_mp, 3L])
  at <- which(w_src | w_mp)
  starts <- .lb_step_starts(scan_code[at], (w_src & c10 == "!")[at], at, n)
  ends <- !is.na(msg) & msg == seq_n & type == "NOTE"
  ends[ends] <- grepl(.lb_rx$step_end, txt[ends], perl = TRUE)

  step <- rep(NA_integer_, n); step_name <- rep(NA_character_, n)
  if (any(starts$n > 0L)) {
    cur <- NA_integer_; cur_name <- NA_character_; n_steps <- 0L; ending <- NA_integer_
    nstart <- starts$n; start_name <- starts$name
    for (i in seq_n) {
      # A step that ended stays set through its ending message, then clears.
      if (!is.na(ending) && (is.na(msg[[i]]) || msg[[i]] != ending)) {
        cur <- NA_integer_; cur_name <- NA_character_; ending <- NA_integer_
      }
      if (nstart[[i]] > 0L) {
        n_steps <- n_steps + nstart[[i]]
        cur <- n_steps; cur_name <- start_name[[i]]; ending <- NA_integer_
      }
      if (ends[[i]]) ending <- i
      step[[i]] <- cur; step_name[[i]] <- cur_name
    }
  }

  data.frame(line = seq_n, type = type, code = code, macro = macro,
             step = step, step_name = step_name, src_line = src, msg = msg,
             text = txt, stringsAsFactors = FALSE)
}

.lb_issues <- function(df, notes = TRUE) {
  empty <- data.frame(line = integer(), type = character(), code = character(),
                      rule = character(), step = integer(), step_name = character(),
                      src_line = integer(), text = character(), stringsAsFactors = FALSE)
  has <- !is.na(df$msg)
  if (!any(has)) return(empty)
  d <- df[has, , drop = FALSE]
  ids <- sort(unique(d$msg))
  grp <- factor(match(d$msg, ids), levels = seq_along(ids))
  text <- unname(vapply(split(d$text, grp), paste, character(1), collapse = " "))
  first <- match(ids, d$msg)  # first line of each message
  ftype <- d$type[first]
  rule <- rep(NA_character_, length(ids))
  is_note <- ftype %in% c("NOTE", "INFO")
  if (notes && any(is_note)) {
    rules <- note_rules()
    for (r in seq_len(nrow(rules))) {  # the first matching rule wins
      todo <- which(is_note & is.na(rule))
      if (!length(todo)) break
      hit <- todo[grepl(rules$pattern[[r]], text[todo], perl = TRUE)]
      rule[hit] <- rules$id[[r]]
    }
  }
  keep <- !is_note | !is.na(rule)
  if (!any(keep)) return(empty)
  f <- first[keep]
  data.frame(line = ids[keep], type = ftype[keep], code = d$code[f], rule = rule[keep],
             step = d$step[f], step_name = d$step_name[f], src_line = d$src_line[f],
             text = text[keep], stringsAsFactors = FALSE)
}
