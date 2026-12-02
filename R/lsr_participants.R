# lsr_participants.R - Survey lifecycle, participant, and response helpers

.lsr_resolve_sid <- function(sid) {
  if (inherits(sid, "lsr_deployment")) {
    sid <- sid$sid
  }
  numeric_sid <- suppressWarnings(as.numeric(sid))
  if (
    length(sid) != 1L ||
      length(numeric_sid) != 1L ||
      is.na(numeric_sid) ||
      numeric_sid < 1 ||
      numeric_sid != as.integer(numeric_sid)
  ) {
    stop("`sid` must be a survey ID (numeric) or an lsr_deployment object.", call. = FALSE)
  }
  as.integer(numeric_sid)
}

.lsr_expect_success <- function(result, method) {
  message <- .lsr_failure(result)
  if (!is.null(message)) {
    stop("LimeSurvey ", method, " failed: ", message, call. = FALSE)
  }
  result
}

.lsr_with_client <- function(fun) {
  client <- .lsr_connect()
  on.exit(.lsr_disconnect(client), add = TRUE)
  fun(client)
}

.lsr_activate_survey <- function(client, sid, settings = list()) {
  .assert_named_list(settings, "settings")
  result <- client$rpc(
    "activate_survey",
    list(client$session_key, .lsr_resolve_sid(sid), settings)
  )
  .lsr_expect_success(result, "activate_survey")
  invisible(.lsr_resolve_sid(sid))
}

.lsr_activate_tokens <- function(client, sid, attributes = character()) {
  if (!is.character(attributes) || any(!nzchar(attributes))) {
    stop("`attributes` must be a character vector of non-empty names.", call. = FALSE)
  }
  result <- client$rpc(
    "activate_tokens",
    list(client$session_key, .lsr_resolve_sid(sid), unname(attributes))
  )
  .lsr_expect_success(result, "activate_tokens")
  invisible(.lsr_resolve_sid(sid))
}

.lsr_participant_records <- function(participants) {
  if (!is.data.frame(participants)) {
    stop("`participants` must be a data frame.", call. = FALSE)
  }
  if (nrow(participants) == 0L) {
    stop("`participants` must contain at least one row.", call. = FALSE)
  }
  if (is.null(names(participants)) || any(!nzchar(names(participants)))) {
    stop("`participants` must have non-empty column names.", call. = FALSE)
  }
  required <- c("firstname", "lastname", "email")
  missing <- setdiff(required, names(participants))
  if (length(missing) > 0L) {
    stop(
      "`participants` must contain columns: ",
      paste(required, collapse = ", "),
      ". Missing: ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  lapply(seq_len(nrow(participants)), function(i) {
    values <- lapply(participants[i, , drop = FALSE], function(x) {
      value <- x[[1L]]
      if (is.na(value)) "" else as.character(value)
    })
    stats::setNames(values, names(participants))
  })
}

.lsr_records_data_frame <- function(records) {
  if (is.null(records) || length(records) == 0L) {
    return(data.frame())
  }
  if (is.data.frame(records)) {
    return(records)
  }
  rows <- lapply(records, function(record) {
    if (!is.list(record)) {
      return(list(value = as.character(record)))
    }
    info <- record$participant_info
    record$participant_info <- NULL
    if (is.list(info)) {
      record <- c(record, info)
    }
    record
  })
  fields <- unique(unlist(lapply(rows, names), use.names = FALSE))
  out <- lapply(fields, function(field) {
    vapply(rows, function(row) {
      value <- row[[field]]
      if (is.null(value) || length(value) == 0L) NA_character_ else as.character(value[[1L]])
    }, character(1L))
  })
  stats::setNames(as.data.frame(out, stringsAsFactors = FALSE), fields)
}

.lsr_add_participants <- function(client, sid, participants, create_tokens = TRUE) {
  if (!is.logical(create_tokens) || length(create_tokens) != 1L || is.na(create_tokens)) {
    stop("`create_tokens` must be TRUE or FALSE.", call. = FALSE)
  }
  result <- client$rpc(
    "add_participants",
    list(
      client$session_key,
      .lsr_resolve_sid(sid),
      .lsr_participant_records(participants),
      create_tokens
    )
  )
  .lsr_expect_success(result, "add_participants")
  .lsr_records_data_frame(result)
}

.lsr_participants <- function(client, sid, unused = FALSE, attributes = NULL,
                              conditions = list(), page_size = 1000L) {
  if (!is.logical(unused) || length(unused) != 1L || is.na(unused)) {
    stop("`unused` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(attributes) && (!is.character(attributes) || any(!nzchar(attributes)))) {
    stop("`attributes` must be NULL or a character vector of non-empty names.", call. = FALSE)
  }
  if (!is.list(conditions)) {
    stop("`conditions` must be a list.", call. = FALSE)
  }
  if (length(page_size) != 1L || is.na(page_size) || page_size < 1L) {
    stop("`page_size` must be a positive number.", call. = FALSE)
  }

  start <- 0L
  pages <- list()
  repeat {
    result <- client$rpc(
      "list_participants",
      list(
        client$session_key,
        .lsr_resolve_sid(sid),
        start,
        as.integer(page_size),
        unused,
        attributes %||% FALSE,
        conditions
      )
    )
    .lsr_expect_success(result, "list_participants")
    page <- .lsr_records_data_frame(result)
    if (nrow(page) == 0L) {
      break
    }
    pages[[length(pages) + 1L]] <- page
    if (nrow(page) < page_size) {
      break
    }
    start <- start + nrow(page)
  }
  if (length(pages) == 0L) data.frame() else do.call(rbind, pages)
}

.lsr_invite_participants <- function(client, sid, tid = NULL, resend = FALSE,
                                     continue_on_error = FALSE) {
  if (!is.null(tid) && (!is.numeric(tid) || any(is.na(tid)))) {
    stop("`tid` must be NULL or a numeric vector of participant IDs.", call. = FALSE)
  }
  if (!is.logical(resend) || length(resend) != 1L || is.na(resend)) {
    stop("`resend` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(continue_on_error) || length(continue_on_error) != 1L || is.na(continue_on_error)) {
    stop("`continue_on_error` must be TRUE or FALSE.", call. = FALSE)
  }
  result <- client$rpc(
    "invite_participants",
    list(
      client$session_key,
      .lsr_resolve_sid(sid),
      if (is.null(tid)) NULL else as.integer(tid),
      !resend,
      continue_on_error
    )
  )
  .lsr_expect_success(result, "invite_participants")
  result
}

.lsr_survey_summary <- function(client, sid) {
  result <- client$rpc(
    "get_summary",
    list(client$session_key, .lsr_resolve_sid(sid), "all")
  )
  .lsr_expect_success(result, "get_summary")
}

.lsr_export_responses <- function(client, sid, file = NULL, format = "csv",
                                  completion = "all", language = NULL,
                                  fields = NULL, options = list()) {
  formats <- c("csv", "doc", "pdf", "xls", "sav", "vv", "json", "r", "rsyntax")
  format <- match.arg(format, formats)
  completion <- match.arg(completion, c("all", "complete", "incomplete"))
  if (!is.null(file) && (!is.character(file) || length(file) != 1L || !nzchar(file))) {
    stop("`file` must be NULL or a non-empty file path.", call. = FALSE)
  }
  if (!is.null(language) && (!is.character(language) || length(language) != 1L || !nzchar(language))) {
    stop("`language` must be NULL or a non-empty language code.", call. = FALSE)
  }
  if (!is.null(fields) && (!is.character(fields) || any(!nzchar(fields)))) {
    stop("`fields` must be NULL or a character vector of non-empty field names.", call. = FALSE)
  }
  .assert_named_list(options, "options")
  result <- client$rpc(
    "export_responses",
    list(
      client$session_key,
      .lsr_resolve_sid(sid),
      format,
      language,
      completion,
      "code",
      "short",
      NULL,
      NULL,
      fields,
      options
    )
  )
  .lsr_expect_success(result, "export_responses")
  if (!is.character(result) || length(result) != 1L) {
    stop("Unexpected response from export_responses.", call. = FALSE)
  }
  payload <- jsonlite::base64_dec(result)
  if (!is.null(file)) {
    writeBin(payload, file)
    return(invisible(file))
  }
  if (identical(format, "csv")) {
    return(utils::read.csv2(
      text = rawToChar(payload),
      check.names = FALSE,
      stringsAsFactors = FALSE
    ))
  }
  payload
}

#' Activate a deployed LimeSurvey survey
#'
#' @param sid Survey ID or an `lsr_deployment` object.
#' @param settings Named list of optional LimeSurvey activation settings.
#' @return The survey ID, invisibly.
#' @export
lsr_activate_survey <- function(sid, settings = list()) {
  .lsr_with_client(function(client) .lsr_activate_survey(client, sid, settings))
}

#' Activate the participant table for a LimeSurvey survey
#'
#' @param sid Survey ID or an `lsr_deployment` object.
#' @param attributes Character vector of custom participant attribute names.
#' @return The survey ID, invisibly.
#' @export
lsr_activate_tokens <- function(sid, attributes = character()) {
  .lsr_with_client(function(client) .lsr_activate_tokens(client, sid, attributes))
}

#' Add survey participants and optionally generate tokens
#'
#' @param sid Survey ID or an `lsr_deployment` object.
#' @param participants Data frame with `firstname`, `lastname`, `email`, and
#'   optional participant/token columns or custom attributes.
#' @param create_tokens Whether LimeSurvey should generate missing tokens.
#' @return A data frame containing LimeSurvey's saved participant records.
#' @export
lsr_add_participants <- function(sid, participants, create_tokens = TRUE) {
  .lsr_with_client(function(client) {
    .lsr_add_participants(client, sid, participants, create_tokens)
  })
}

#' List survey participants and tokens
#'
#' @param sid Survey ID or an `lsr_deployment` object.
#' @param unused Return only participants with unused tokens.
#' @param attributes Optional custom participant attributes to include.
#' @param conditions LimeSurvey participant conditions.
#' @param page_size Number of participants requested per API call.
#' @return A data frame of participant and token data.
#' @export
lsr_participants <- function(sid, unused = FALSE, attributes = NULL,
                             conditions = list(), page_size = 1000L) {
  .lsr_with_client(function(client) {
    .lsr_participants(client, sid, unused, attributes, conditions, page_size)
  })
}

#' Send survey invitations to participants
#'
#' @param sid Survey ID or an `lsr_deployment` object.
#' @param tid Optional numeric vector of participant IDs. `NULL` sends all due
#'   invitations according to LimeSurvey's invitation settings.
#' @param resend Whether to resend already-sent invitations.
#' @param continue_on_error Whether LimeSurvey should continue after an invalid
#'   participant or send failure.
#' @return The LimeSurvey result for each send action.
#' @export
lsr_invite_participants <- function(sid, tid = NULL, resend = FALSE,
                                    continue_on_error = FALSE) {
  .lsr_with_client(function(client) {
    .lsr_invite_participants(client, sid, tid, resend, continue_on_error)
  })
}

#' Get LimeSurvey fieldwork summary statistics
#'
#' @param sid Survey ID or an `lsr_deployment` object.
#' @return LimeSurvey summary statistics.
#' @export
lsr_survey_summary <- function(sid) {
  .lsr_with_client(function(client) .lsr_survey_summary(client, sid))
}

#' Export LimeSurvey responses
#'
#' @param sid Survey ID or an `lsr_deployment` object.
#' @param file Optional output file. When `NULL`, CSV exports are returned as a
#'   data frame and all other formats as raw bytes.
#' @param format LimeSurvey response export format.
#' @param completion Response completion status to export.
#' @param language Optional language code.
#' @param fields Optional response fields to include.
#' @param options Named list of LimeSurvey export options.
#' @return A data frame, raw vector, or `file` invisibly when `file` is supplied.
#' @export
lsr_export_responses <- function(sid, file = NULL, format = "csv",
                                 completion = "all", language = NULL,
                                 fields = NULL, options = list()) {
  .lsr_with_client(function(client) {
    .lsr_export_responses(
      client, sid, file, format, completion, language, fields, options
    )
  })
}