# lsr_sid.R - Remote deployment SID write-back
#
#
# `sid` is seed metadata (see LS_SETTINGS, s_row = FALSE).
# After a deployment the ID is written back to the seed file with a surgical
# text edit so comments, key order, and quoting are preserved.
#' Write the LimeSurvey survey ID to a seed
#'
#' Updates `settings$sid` in memory and, when a YAML settings file can be
#' determined, writes the value back while preserving comments and key order.
#'
#' @param seed Survey definition accepted by [load_seed()].
#' @param sid Survey ID (integer or numeric string).
#' @param file Optional YAML settings path.
#' @return The updated seed, invisibly.
#' @export
lsr_write_sid <- function(seed, sid, file = NULL) {
  if (!.is_num(sid)) {
    stop("`sid` must be a survey ID (numeric).", call. = FALSE)
  }
  raw <- seed
  seed <- .seed_load_for_writeback(raw)
  seed$settings$sid <- as.integer(sid)

  path <- file %||% .seed_settings_path(raw)
  if (is.null(path)) {
    warning(
      "No seed file could be determined; the ID was only updated in memory.",
      call. = FALSE
    )
  } else {
    .seed_set_sid_text(path, "sid", as.integer(sid))
  }
  invisible(seed)
}
# Internal seed loading

.seed_load_for_writeback <- function(raw) {
  if (
    is.character(raw) &&
      length(raw) == 1L &&
      !dir.exists(raw) &&
      file.exists(raw)
  ) {
    parsed <- yaml::read_yaml(raw)
    if (is.list(parsed) && all(c("settings", "structure") %in% names(parsed))) {
      return(load_seed(raw))
    }
    if (is.list(parsed) && is.list(parsed$settings)) {
      return(parsed)
    }
    return(list(settings = parsed, structure = NULL))
  }
  load_seed(raw)
}


# Settings file location

.seed_settings_path <- function(input) {
  if (is.character(input) && length(input) == 1L) {
    if (dir.exists(input)) {
      files <- list.files(
        input,
        pattern = "\\.yml$|\\.yaml$",
        ignore.case = TRUE
      )
      settings_files <- files[
        grepl("^settings\\.(yml|yaml)$", files, ignore.case = TRUE)
      ]
      if (length(settings_files) == 1L) {
        return(file.path(input, settings_files))
      }
      return(NULL)
    }
    if (file.exists(input) && tools::file_ext(input) %in% c("yml", "yaml")) {
      return(input)
    }
    return(NULL)
  }

  if (
    is.list(input) &&
      !is.null(names(input)) &&
      "settings" %in% names(input) &&
      is.character(input[["settings"]]) &&
      length(input[["settings"]]) == 1L &&
      file.exists(input[["settings"]])
  ) {
    return(input[["settings"]])
  }

  NULL
}


# YAML text update
.seed_set_sid_text <- function(path, key, value) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    stop("Seed file does not exist: ", path, call. = FALSE)
  }
  value <- as.character(value)

  raw_bytes <- readBin(path, "raw", n = file.size(path))
  crlf <- file.size(path) > 1L &&
    any(raw_bytes[-file.size(path)] == 13 & raw_bytes[-1] == 10)
  final_newline <- length(raw_bytes) > 0L &&
    raw_bytes[[length(raw_bytes)]] == as.raw(10)

  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  n <- length(lines)

  if (any(grepl("^\\s*(settings|sid)\\s*:\\s*[\\[{]", lines))) {
    stop(
      "Refusing to edit flow-style YAML (e.g. 'settings: {...}'); ",
      "convert the settings block to block style first.",
      call. = FALSE
    )
  }

  key_line <- grepl("^[A-Za-z_][A-Za-z0-9_.-]*:", lines)
  settings_idx <- which(key_line & grepl("^settings:[ \t]*(#.*)?$", lines))

  if (length(settings_idx) == 1L) {
    # combined YAML: the block runs from after `settings:` until the next
    # top-level key
    start <- settings_idx + 1L
    end <- n
    for (i in seq(settings_idx + 1L, n)) {
      if (key_line[i]) {
        end <- i - 1L
        break
      }
    }
  } else {
    # settings-only file: the whole file is the block
    start <- 1L
    end <- n
  }

  in_block <- seq(start, end)
  block_lines <- lines[in_block]
  content <- which(
    grepl("^\\s*\\S", block_lines) & !grepl("^\\s*#", block_lines)
  )
  key_re <- paste0("^\\s*", key, ":(\\s|\\t|$)")
  key_at <- in_block[grepl(key_re, block_lines)]

  if (length(content) > 0L) {
    first <- lines[[in_block[[content[[1L]]]]]]
    indent <- paste(
      rep(" ", nchar(first) - nchar(sub("^\\s+", "", first))),
      collapse = ""
    )
  } else {
    indent <- "  "
  }

  if (length(key_at) > 1L) {
    stop(
      "Found multiple '",
      key,
      "' entries in the settings block of ",
      path,
      ". Remove the duplicates first.",
      call. = FALSE
    )
  }

  if (length(key_at) == 1L) {
    # Replace in place, keeping indentation and trailing comment.
    idx <- key_at[[1L]]
    orig <- lines[[idx]]
    comment <- sub(paste0("^[ \t]*", key, ":[^#]*"), "", orig)
    comment <- sub("^[ \t]+", "", comment)
    lines[[idx]] <- paste0(
      indent,
      key,
      ": ",
      value,
      if (nzchar(comment)) paste0(" ", comment) else ""
    )
  } else {
    # Insert after the last value line of the settings block.
    insert_at <- length(lines)
    if (insert_at == length(lines) && length(content) > 0L) {
      insert_at <- in_block[[content[[length(content)]]]]
    }
    if (length(content) == 0L && length(settings_idx) == 1L) {
      insert_at <- settings_idx
    }
    lines <- append(lines, paste0(indent, key, ": ", value), after = insert_at)
  }

  sep <- if (crlf) "\r\n" else "\n"
  text <- paste0(paste(lines, collapse = sep), if (final_newline) sep else "")
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeLines(text, con, sep = "", useBytes = TRUE)
  invisible(path)
}
