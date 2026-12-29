# =============================================================================
# Tool: inception_words
# Description: The words a person writes for the inception report, kept in a text file beside
#              inception.yml, so that the report can be made afresh without losing them
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-29
# Tier: 1
# Inputs: the report's blocks, and inception_words.md
# Outputs: the blocks with the words in place; inception_words.md, made or added to
# Dependencies: reach.utils
# =============================================================================

# inception_words.md has the report's headings, and under each its prompts as quoted lines (> ...).
# The words under a prompt take its place in the report. A prompt is known by the headings above it
# and its own text.

.words_top <- c(
  "<!--",
  "Your words for the inception report. Write under a line that starts with >, and run",
  "inception_report() again: what you write takes that prompt's place. Leave the headings and the",
  "lines that start with > as they are.",
  "",
  "A blank line ends a paragraph. Lines that start with - make a list. Fill in a table between its",
  "bars, and add rows as you need them. A picture is a line of its own, a PNG or JPEG in this",
  "folder:",
  "![Its caption](picture.png)",
  "",
  "flode never changes what is here. It adds the prompts for a new gauge at the end.",
  "-->")

.words_key <- function(path, prompt) {
  paste(c(path, gsub("\\s+", " ", trimws(prompt))), collapse = " > ")
}

# The headings above each block, those of level 2 to 4, as a list of paths named by level.
.block_paths <- function(blocks) {
  path <- character(0)
  lapply(blocks, function(b) {
    if (b$kind == "heading") path <<- .path_below(path, b$level, b$text)
    path
  })
}

.path_below <- function(path, level, text) {
  c(path[as.integer(names(path)) < level], stats::setNames(text, level))[level > 1L]
}

# Every prompt in the report: its path, text and key, and the table to fill in that follows it.
.report_prompts <- function(blocks) {
  paths <- .block_paths(blocks)
  at <- which(vapply(blocks, `[[`, "", "kind") == "prompt")
  lapply(at, function(i) {
    after <- if (i < length(blocks)) blocks[[i + 1L]]
    list(at = i, path = paths[[i]], text = blocks[[i]]$text,
         key = .words_key(paths[[i]], blocks[[i]]$text),
         table = if (isTRUE(after$to_fill)) after$table)
  })
}

.table_lines <- function(table) {
  row <- function(cells) paste0("| ", paste(cells, collapse = " | "), " |")
  c(row(names(table)), row(rep("---", ncol(table))),
    apply(as.matrix(table), 1L, row, simplify = TRUE))
}

# The file's lines for some prompts, with the headings that are not already above each.
.words_lines <- function(prompts) {
  above <- character(0)
  unlist(lapply(prompts, function(p) {
    same <- 0L
    while (same < min(length(p$path), length(above)) &&
             identical(p$path[same + 1L], above[same + 1L])) {
      same <- same + 1L
    }
    new <- p$path[seq_along(p$path) > same]
    above <<- p$path
    c(rbind(rep("", length(new)), paste(strrep("#", as.integer(names(new))), new)),
      "", paste(">", p$text), "", if (!is.null(p$table)) .table_lines(p$table))
  }))
}

# The file's words as a list by key, each with the lines written there.
.words_read <- function(file) {
  text <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  lines <- strsplit(gsub("(?s)<!--.*?-->", "", sub("^\ufeff", "", text), perl = TRUE), "\n")[[1L]]
  path <- character(0)
  key <- .words_key(path, "")
  seen <- character(0)
  words <- list()
  for (line in sub("\\s+$", "", lines)) {
    if (grepl("^#{2,4} ", line)) {
      path <- .path_below(path, nchar(sub("^(#+).*", "\\1", line)), trimws(sub("^#+", "", line)))
      key <- .words_key(path, "")
    } else if (grepl("^> ?", line)) {
      key <- .words_key(path, sub("^> ?", "", line))
      seen <- c(seen, key)
    } else {
      words[[key]] <- c(words[[key]], line)
    }
  }
  list(seen = seen, words = Filter(function(l) any(nzchar(l)), words))
}

# Written lines as report blocks. `folder` is where pictures are looked for.
.words_blocks <- function(lines, folder) {
  kind_of <- function(line) {
    if (!nzchar(line)) return("blank")
    if (startsWith(line, "|")) return("table")
    if (grepl("^!\\[.*\\]\\(.+\\)$", line)) return("picture")
    if (grepl("^[-*] ", line)) return("item")
    if (grepl("^[0-9]+[.)] ", line)) return("numbered")
    "text"
  }
  blocks <- list()
  open <- NULL
  close_open <- function() {
    if (is.null(open)) return()
    blocks[[length(blocks) + 1L]] <<- switch(open$kind,
      table = list(.words_table(open$lines)),
      picture = list(.words_picture(open$lines, folder)),
      item = list(reach.utils::report_list(open$lines)),
      list(reach.utils::report_text(open$lines)))
    open <<- NULL
  }
  for (line in trimws(lines)) {
    kind <- kind_of(line)
    if (kind == "blank") {
      close_open()
    } else if (kind == "text" && !is.null(open) && open$kind %in% c("text", "item", "numbered")) {
      # A line of text goes on with the paragraph or the item above it.
      last <- length(open$lines)
      open$lines[last] <- paste(open$lines[last], line)
    } else if (!is.null(open) && kind == open$kind && kind %in% c("table", "item")) {
      open$lines <- c(open$lines, sub("^[-*] +", "", line))
    } else {
      close_open()
      open <- list(kind = kind, lines = sub("^[-*] +", "", line))
    }
  }
  close_open()
  Filter(Negate(is.null), unlist(blocks, recursive = FALSE))
}

# A Markdown table as a table block. Rows with nothing in them are dropped.
.words_table <- function(lines) {
  cells <- lapply(lines, function(l) {
    inside <- sub("\\|\\s*$", "", sub("^\\|", "", l))
    trimws(gsub("\\|", "|", strsplit(paste0(inside, " "), "(?<!\\\\)\\|", perl = TRUE)[[1L]],
                fixed = TRUE))
  })
  rule <- vapply(cells, function(x) all(grepl("^:?-+:?$", x)), logical(1))
  head <- cells[[1L]]
  rows <- cells[-1L][!rule[-1L]]
  rows <- Filter(function(x) any(nzchar(x)), rows)
  if (!length(rows)) return(NULL)
  wide <- max(lengths(c(list(head), rows)))
  fill <- function(x) c(x, rep("", wide - length(x)))
  table <- as.data.frame(do.call(rbind, lapply(rows, fill)))
  names(table) <- fill(head)
  reach.utils::report_table(table)
}

.words_picture <- function(line, folder) {
  file <- .inception_path(folder, sub("^!\\[.*\\]\\((.+)\\)$", "\\1", line))
  if (!file.exists(file) || !grepl("\\.(png|jpe?g)$", file, ignore.case = TRUE)) {
    return(reach.utils::report_alert(paste("There is no PNG or JPEG at", file), FALSE))
  }
  reach.utils::report_image(file, sub("^!\\[(.*)\\]\\(.+\\)$", "\\1", line))
}

# What has been written for each prompt, by key, once the file is made or has the prompts it lacked.
# `problems` names words whose prompt or heading is not in the report.
.inception_words <- function(blocks, file) {
  prompts <- .report_prompts(blocks)
  keys <- vapply(prompts, `[[`, "", "key")
  if (!file.exists(file)) {
    .words_write(c(.words_top, .words_lines(prompts)), file, "wb")
    message("Made ", file, ": write your part of the report there.")
    return(list(words = list(), problems = character(0)))
  }
  got <- .words_read(file)
  new <- !keys %in% got$seen
  if (any(new)) {
    .words_write(c("", .words_lines(prompts[new])), file, "ab")
    message("Added ", sum(new), " prompt", if (sum(new) > 1L) "s", " at the end of ", file, ".")
  }
  # A table left as it came is not something written.
  tables <- stats::setNames(lapply(prompts, `[[`, "table"), keys)
  written <- got$words
  for (k in names(written)) {
    lines <- written[[k]]
    blank <- if (!is.null(tables[[k]])) .table_lines(tables[[k]])
    if (all(lines[nzchar(lines)] %in% blank)) written[[k]] <- NULL
  }
  headings <- vapply(unique(Filter(length, .block_paths(blocks))), .words_key, "", prompt = "")
  lost <- setdiff(names(written), c(keys, headings))
  list(words = written, problems = if (length(lost)) {
    paste0(basename(file), " has words that no prompt in the report asks for, so they are left ",
           "out: ", sub(" > $", "", lost), ".")
  })
}

.words_write <- function(lines, file, mode) {
  con <- file(file, mode)
  on.exit(close(con))
  writeLines(enc2utf8(lines), con, useBytes = TRUE)
}

# The report's blocks with what has been written in place of its prompt, and of the table to fill in
# after it. Words straight under a heading, before any prompt, follow the heading.
.with_words <- function(blocks, words, folder) {
  if (!length(words)) return(blocks)
  paths <- .block_paths(blocks)
  skip <- FALSE
  out <- lapply(seq_along(blocks), function(i) {
    b <- blocks[[i]]
    if (isTRUE(b$to_fill) && skip) {
      skip <<- FALSE
      return(NULL)
    }
    skip <<- FALSE
    if (b$kind == "heading") {
      said <- words[[.words_key(paths[[i]], "")]]
      return(c(list(b), if (length(paths[[i]])) .words_blocks(said, folder)))
    }
    said <- if (b$kind == "prompt") words[[.words_key(paths[[i]], b$text)]]
    if (is.null(said)) return(list(b))
    skip <<- TRUE
    .words_blocks(said, folder)
  })
  unlist(out, recursive = FALSE)
}
