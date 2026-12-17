# The fixtures live in spec/fixtures at the repository root and are shared
# with the Python and SAS packages. Tests that need them skip when the
# package is checked outside the repository.
spec_dir <- function() {
  d <- normalizePath(".", winslash = "/")
  for (i in 1:6) {
    cand <- file.path(d, "spec", "fixtures")
    if (dir.exists(cand)) return(cand)
    d <- dirname(d)
  }
  NULL
}

as_chr <- function(df) {
  out <- lapply(df, function(col) {
    col <- as.character(col)
    col[is.na(col)] <- ""
    col
  })
  as.data.frame(out, stringsAsFactors = FALSE)
}

read_expected <- function(path) {
  utils::read.csv(path, colClasses = "character", na.strings = character(),
                  encoding = "UTF-8", check.names = FALSE)
}

fixtures <- function() {
  d <- spec_dir()
  if (is.null(d)) skip("spec/fixtures not found (outside the repository)")
  sort(list.files(d, pattern = "\\.log$", full.names = TRUE))
}

test_that("read_log() matches every shared fixture", {
  for (log in fixtures()) {
    want <- read_expected(sub("\\.log$", ".read_log.csv", log))
    got <- as_chr(read_log(log))
    expect_identical(names(got), names(want), label = basename(log))
    for (col in names(want)) {
      expect_identical(got[[col]], want[[col]],
                       label = paste(basename(log), col))
    }
  }
})

test_that("log_issues() matches every shared fixture", {
  for (log in fixtures()) {
    want <- read_expected(sub("\\.log$", ".issues.csv", log))
    for (got in list(log_issues(log), log_issues(read_log(log)))) {
      got <- as_chr(got)
      expect_identical(names(got), names(want), label = basename(log))
      expect_identical(nrow(got), nrow(want), label = basename(log))
      for (col in names(want)) {
        expect_identical(got[[col]], want[[col]], label = paste(basename(log), col))
      }
    }
  }
})

test_that("column types are stable", {
  df <- read_log(system.file("extdata", "example.log", package = "tandemlogbook"))
  expect_named(df, c("line", "type", "code", "macro", "step", "step_name",
                     "src_line", "msg", "text"))
  expect_type(df$line, "integer")
  expect_type(df$step, "integer")
  expect_type(df$text, "character")
  expect_false(anyNA(df$text))
})

test_that("text input and character vectors work", {
  a <- read_log("1          data a;\nERROR: boom\n")
  b <- read_log(c("1          data a;", "ERROR: boom"))
  expect_identical(a, b)
  expect_identical(a$type, c("SOURCE", "ERROR"))
  expect_identical(a$step_name, c("DATA", "DATA"))
})

test_that("vectors of lines and connections keep trailing empty lines (#5)", {
  expect_identical(read_log(c("NOTE: a", "", ""))$type, c("NOTE", "BLANK", "BLANK"))
  expect_identical(nrow(read_log(c("x", ""))), 2L)
  expect_identical(read_log(c("x", "")), read_log("x\n\n"))
  expect_identical(nrow(read_log("")), 0L)
  expect_identical(nrow(read_log(character())), 0L)
  expect_error(read_log(NA_character_), "must not contain NA")
  expect_error(read_log(c("x", NA)), "must not contain NA")
  p <- tempfile(fileext = ".log")
  writeBin(charToRaw("NOTE: a\n  b\n\n\n"), p)
  a <- read_log(p)
  expect_identical(nrow(a), 4L)
  expect_identical(read_log(readLines(p)), a)
  con <- file(p)
  on.exit(close(con))
  expect_identical(read_log(con), a)
})

test_that("wrong input types and directories are errors (#7)", {
  for (bad in list(42, NULL, TRUE, list("NOTE: a"), charToRaw("NOTE: x\n"))) {
    expect_error(read_log(bad), "must be a path or character vector")
    expect_error(log_issues(bad), "must be a path or character vector")
  }
  expect_error(read_log(tempdir()), "is a directory")
  df <- read_log("no_such_file_4711.log")
  expect_identical(df$type, "TEXT")
  expect_identical(df$text, "no_such_file_4711.log")
})

test_that("source echo needs the column layout", {
  df <- read_log("1          data a;\n42\n12345 not source\n")
  expect_identical(df$type, c("SOURCE", "TEXT", "TEXT"))
})

test_that("a '!+' line is a wrapped %INCLUDE source line (#3)", {
  df <- read_log("3         +data a;\n3        !+y=1;\n")
  expect_identical(df$type, c("SOURCE", "SOURCE"))
  expect_identical(df$text, c("data a;", "y=1;"))
  expect_identical(df$src_line, c(3L, 3L))
  df <- read_log("1          x = 1\n1        !+data; proc print;\n")
  expect_identical(df$step_name, c(NA, "PROC PRINT"))
})

test_that("comments and macro definitions do not start steps", {
  df <- read_log(paste0(
    "1          /* data x; */ %macro m; proc print; run; %mend;\n",
    "2          proc means; run;\n"))
  expect_identical(df$step, c(NA, 1L))
  expect_identical(df$step_name[[2]], "PROC MEANS")
})

test_that("block comments are removed from MPRINT lines (#4)", {
  df <- read_log("MPRINT(M):   /* setup */ proc print data=a;\n")
  expect_identical(df$step, 1L)
  expect_identical(df$step_name, "PROC PRINT")
  df <- read_log(paste0("MPRINT(M):   /* a\n",
                        "1          data x;\n",
                        "MPRINT(M):   proc print; */ proc sort;\n"))
  expect_identical(df$step_name, c(NA, "DATA", "PROC SORT"))
})

test_that("notes = FALSE keeps only errors and warnings", {
  df <- log_issues(system.file("extdata", "example.log", package = "tandemlogbook"),
                   notes = FALSE)
  expect_setequal(unique(df$type), c("ERROR", "WARNING"))
})

test_that("empty log and logs without issues", {
  expect_identical(nrow(read_log("")), 0L)
  expect_identical(nrow(log_issues("NOTE: all good\n")), 0L)
})

test_that("undecodable bytes do not fail", {
  p <- tempfile(fileext = ".log")
  writeBin(c(charToRaw("NOTE: caf"), as.raw(0xe9), charToRaw(" is uninitialized.\n")), p)
  df <- read_log(p)
  expect_identical(df$type, "NOTE")
  expect_identical(read_log(p, encoding = "latin1")$text, "café is uninitialized.")
})

test_that("a wrong data frame is rejected", {
  expect_error(log_issues(data.frame(x = 1)), "not a read_log")
})

test_that("rules load and match the spec copy", {
  rules <- note_rules()
  expect_gt(nrow(rules), 20)
  expect_named(rules, c("id", "pattern", "description"))
  for (p in rules$pattern) expect_silent(grepl(p, "x", perl = TRUE))
  d <- spec_dir()
  if (!is.null(d)) {
    spec <- utils::read.csv(file.path(dirname(d), "note_rules.csv"), stringsAsFactors = FALSE)
    expect_identical(rules, spec)
  }
})

bytes_log <- function(data, encoding = "UTF-8") {
  p <- tempfile(fileext = ".log")
  writeBin(as.raw(data), p)
  read_log(p, encoding = encoding)
}
u <- function(...) intToUtf8(c(...))
rc <- u(0xFFFD)
ascii <- function(x) as.integer(charToRaw(x))

test_that("whitespace and character classes are ASCII (#8)", {
  df <- bytes_log(c(ascii("NOTE: a\n"), 0xc2, 0xa0, ascii("\n   x\n")))
  expect_identical(df$type, c("NOTE", "TEXT", "TEXT"))
  expect_identical(df$text[[2]], u(0xA0))
  expect_identical(bytes_log(c(ascii("NOTE: a"), 0xc2, 0xa0, 0x0a))$text, paste0("a", u(0xA0)))
  expect_identical(bytes_log(c(0xe2, 0x80, 0x83, 0x0a))$type, "TEXT")
  expect_identical(bytes_log(c(0x0b, 0x09, 0x20, 0x0a))$type, "BLANK")
  expect_identical(read_log(paste0("ERROR ", u(0xFF12, 0xFF12), "-322: x\n"))$type, "TEXT")
  expect_identical(read_log(paste0("1          proc m", u(0xE9), "ans data=a;\n"))$step_name, "PROC M")
  header <- paste0("x\n1", strrep(" ", 25), "Le SAS   10:15 jeudi, f", u(0xE9), "vrier 29, 2024\n")
  expect_identical(read_log(header)$type, c("TEXT", "SOURCE"))
  expect_identical(log_issues(paste0("NOTE: x ", u(0xE9), "Invalid y\n"))$rule, "invalid")
})

test_that("NUL bytes are dropped and UTF-16 decodes (#8)", {
  expect_identical(bytes_log(c(ascii("NOTE: a"), 0x00, ascii("b\n")))$text, "ab")
  utf16 <- c(0xff, 0xfe, as.vector(rbind(ascii("NOTE: x\n"), 0)))
  df <- bytes_log(utf16, encoding = "UTF-16")
  expect_identical(df$type, "NOTE")
  expect_identical(df$text, "x")
  expect_identical(bytes_log(utf16)$text, paste0(rc, rc, "NOTE: x"))
})

test_that("one U+FFFD per undecodable byte (#8)", {
  expect_identical(bytes_log(c(ascii("NOTE: a"), 0xe2, 0x82, ascii(" b\n")))$text,
                   paste0("a", rc, rc, " b"))
  expect_identical(bytes_log(c(ascii("NOTE: a"), 0xf0, 0x9f, 0x98, ascii(" b\n")))$text,
                   paste0("a", rc, rc, rc, " b"))
  df <- bytes_log(c(ascii("NOTE: "), 0x81, 0x8d, 0x8f, 0x90, 0x9d, 0x20, 0x80, ascii(" x\n")),
                  encoding = "cp1252")
  expect_identical(df$text, paste0(strrep(rc, 5), " ", u(0x20AC), " x"))
})
