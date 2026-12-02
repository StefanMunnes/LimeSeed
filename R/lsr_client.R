# lsr_client.R - LimeSurvey RemoteControl 2 API client
#
#
# Server prerequisites:
#   - Global settings > Interfaces > RPC enabled, JSON-RPC selected
#   - the API user needs the relevant survey permissions
#   - endpoint: https://<host>/<limesurvey dir>/index.php/admin/remotecontrol
#
# Reference: https://www.limesurvey.org/manual/RemoteControl_2_API
#            https://api.limesurvey.org/classes/remotecontrol-handle.html
#
# The client object carries an `rpc` closure so tests can swap the HTTP
# layer for a stub without touching a server.

# Transport

.lsr_endpoint <- function(base_url) {
  paste0(sub("/+$", "", base_url), "/index.php/admin/remotecontrol")
}

.lsr_rpc <- function(endpoint, method, params = list(), simplify = FALSE, timeout = 120L) {
  resp <- httr2::request(endpoint) |>
    # params must be an unnamed list so it serialises as a JSON array
    httr2::req_body_json(
      list(method = method, params = params, id = 1L),
      auto_unbox = TRUE
    ) |>
    httr2::req_headers(Accept = "application/json") |>
    httr2::req_timeout(timeout) |>
    # LimeSurvey reports API errors inside a 200 response; inspect the body
    httr2::req_error(is_error = \(r) FALSE) |>
    httr2::req_perform()

  if (httr2::resp_status(resp) >= 300) {
    stop(
      "HTTP ",
      httr2::resp_status(resp),
      " from LimeSurvey (",
      method,
      "): ",
      httr2::resp_body_string(resp),
      call. = FALSE
    )
  }

  # Some servers answer with Content-Type: text/javascript, so parse text ourselves
  txt <- httr2::resp_body_string(resp)
  body <- tryCatch(
    jsonlite::fromJSON(txt, simplifyVector = simplify),
    error = function(e) {
      stop(
        "Unparseable response from LimeSurvey (",
        method,
        "): ",
        substr(txt, 1L, 300L),
        call. = FALSE
      )
    }
  )

  if (!is.null(body$error)) {
    stop(
      "LimeSurvey API error (",
      method,
      "): ",
      body$error$message,
      call. = FALSE
    )
  }

  body$result
}

.lsr_failure <- function(x) {
  if (!is.list(x) || is.null(x$status)) {
    return(NULL)
  }
  # RC2 methods return {status = "OK"} on success; that is not a failure.
  if (identical(x$status, "OK")) {
    return(NULL)
  }
  code <- if (is.null(x$error_code)) "" else paste0(" [", x$error_code, "]")
  paste0(x$status, code)
}


# Session

.lsr_login <- function(endpoint, username, password) {
  key <- .lsr_rpc(endpoint, "get_session_key", list(username, password))
  if (!is.character(key) || length(key) != 1L) {
    msg <- .lsr_failure(key)
    if (is.null(msg)) {
      msg <- "unexpected response"
    }
    stop("Login failed: ", msg, call. = FALSE)
  }
  key
}

.lsr_logout <- function(client) {
  if (is.null(client$session_key)) {
    return(invisible(TRUE))
  }
  tryCatch(
    client$rpc("release_session_key", list(client$session_key)),
    error = function(e) NULL
  )
  invisible(TRUE)
}

# Survey methods

.lsr_import_survey <- function(client, file, type = "txt") {
  type <- match.arg(type, c("lss", "csv", "txt", "lsa"))
  if (!is.character(file) || length(file) != 1L || !file.exists(file)) {
    stop("Survey file does not exist: ", file, call. = FALSE)
  }

  payload <- readBin(file, what = "raw", n = file.size(file))
  # jsonlite::base64_enc() inserts newlines in long payloads; strip them
  b64 <- gsub("\\s+", "", jsonlite::base64_enc(payload))

  res <- client$rpc("import_survey", list(client$session_key, b64, type))
  if (!is.numeric(res) || length(res) != 1L || is.na(res)) {
    msg <- .lsr_failure(res)
    if (is.null(msg)) {
      msg <- "unexpected response"
    }
    stop("Survey import failed: ", msg, call. = FALSE)
  }
  as.integer(res)
}

.lsr_delete_survey <- function(client, survey_id) {
  res <- client$rpc("delete_survey", list(client$session_key, as.integer(survey_id)))
  if (!identical(.lsr_failure(res), NULL) || !identical(res$status, "OK")) {
    msg <- .lsr_failure(res)
    if (is.null(msg)) {
      msg <- "unexpected response"
    }
    stop("Deleting survey ", survey_id, " failed: ", msg, call. = FALSE)
  }
  invisible(as.integer(survey_id))
}

.lsr_list_surveys <- function(client, username = NULL) {
  params <- list(client$session_key)
  if (!is.null(username)) {
    params <- c(params, list(username))
  }
  res <- client$rpc("list_surveys", params, simplify = TRUE)
  msg <- .lsr_failure(res)
  if (!is.null(msg)) {
    stop("Listing surveys failed: ", msg, call. = FALSE)
  }
  res
}

.lsr_summary <- function(client, sid) {
  res <- tryCatch(
    client$rpc("get_survey_properties", list(client$session_key, as.integer(sid))),
    error = function(e) NULL
  )
  if (is.null(res)) {
    return(NA_integer_)
  }
  values <- unlist(res, use.names = TRUE)
  candidates <- values[grepl("completed|responses|response_count|participation", names(values), ignore.case = TRUE)]
  if (length(candidates) == 0L) {
    return(NA_integer_)
  }
  value <- suppressWarnings(as.integer(candidates[[1L]]))
  if (is.na(value)) NA_integer_ else value
}


# Client and public survey listing

.lsr_client_new <- function(endpoint, url, session_key, rpc) {
  structure(
    list(
      endpoint = endpoint,
      url = url,
      session_key = session_key,
      rpc = rpc
    ),
    class = "lsr_client"
  )
}

.lsr_client <- function(
  url = Sys.getenv("LIMESURVEY_URL"),
  username = Sys.getenv("LIMESURVEY_USER"),
  password = Sys.getenv("LIMESURVEY_PASSWORD")
) {
  if (!nzchar(url)) {
    stop(
      "No LimeSurvey URL given. Set LIMESURVEY_URL.",
      call. = FALSE
    )
  }
  if (!nzchar(username) || !nzchar(password)) {
    stop(
      "No LimeSurvey credentials given. Set LIMESURVEY_USER and ",
      "LIMESURVEY_PASSWORD.",
      call. = FALSE
    )
  }

  endpoint <- .lsr_endpoint(url)
  rpc <- function(method, params = list(), simplify = FALSE) {
    .lsr_rpc(endpoint, method, params, simplify = simplify)
  }

  session_key <- .lsr_login(endpoint, username, password)
  message("Logged in to LimeSurvey at ", url)
  .lsr_client_new(endpoint, url, session_key, rpc)
}

.lsr_connect <- function() {
  .lsr_client()
}

.lsr_disconnect <- function(client) {
  .lsr_logout(client)
}

.lsr_surveys <- function(client) {
  if (!inherits(client, "lsr_client")) {
    stop("`client` must be an lsr_client object.", call. = FALSE)
  }
  res <- .lsr_list_surveys(client)
  if (is.null(res) || !is.data.frame(res)) {
    stop("Unexpected response from list_surveys.", call. = FALSE)
  }
  keep <- intersect(c("sid", "surveyls_title", "active"), names(res))
  out <- res[keep]
  out$answer_count <- vapply(out$sid, function(sid) .lsr_summary(client, sid), integer(1L))
  out
}

#' List surveys visible to the configured API user
#'
#' Connects with `LIMESURVEY_URL`, `LIMESURVEY_USER`, and
#' `LIMESURVEY_PASSWORD`, then releases the session after listing surveys.
#'
#' @return A data frame with one row per survey.
#' @examples
#' \dontrun{
#' lsr_list_surveys()
#' }
#' @export
lsr_list_surveys <- function() {
  client <- .lsr_connect()
  on.exit(.lsr_disconnect(client), add = TRUE)
  .lsr_surveys(client)
}



