# lsr_deploy.R - LimeSurvey RemoteControl deployment policy

.lsr_plan <- function(requested, existing) {
  requested <- if (is.null(requested)) "" else as.character(requested)
  row <- existing[existing$sid == requested, , drop = FALSE]
  if (!nzchar(requested)) {
    return(list(
      action = "create",
      target = NULL,
      delete = FALSE,
      previous = NULL
    ))
  }
  if (nrow(row) == 0L) {
    return(list(
      action = "import",
      target = requested,
      delete = FALSE,
      previous = NULL
    ))
  }
  list(
    action = "replace",
    target = requested,
    delete = FALSE,
    previous = requested
  )
}

.lsr_confirm_replace <- function(row, sid, confirm_sid = NULL) {
  active <- as.character(row$active[[1L]] %||% "unknown")
  answers <- as.character(row$answer_count[[1L]] %||% "unknown")
  title <- as.character(row$surveyls_title[[1L]] %||% "")
  cat(
    "Existing LimeSurvey survey\n",
    "  sid: ",
    sid,
    "\n  title: ",
    title,
    "\n  active: ",
    active,
    "\n  answers: ",
    answers,
    "\nReplacing it deletes the survey and its stored responses.\n",
    sep = ""
  )
  if (is.null(confirm_sid)) {
    cat("Type ", sid, " to continue, or press Enter to cancel: ", sep = "")
    return(identical(trimws(readLines(n = 1L)), as.character(sid)))
  }
  if (!.is_num(confirm_sid)) {
    stop("`confirm_sid` must be a survey ID (numeric).", call. = FALSE)
  }
  identical(as.character(confirm_sid), as.character(sid))
}

.lsr_open_url <- function(url) {
  if (!is.character(url) || length(url) != 1L || !nzchar(url)) {
    stop("`url` must be a non-empty URL.", call. = FALSE)
  }
  utils::browseURL(url)
  invisible(url)
}

#' Open a LimeSurvey survey in the default browser
#' @param sid Survey ID, or an `lsr_deployment` result.
#' @return The URL invisibly.
#' @export
lsr_open_ls <- function(sid) {
  if (inherits(sid, "lsr_deployment")) {
    return(.lsr_open_url(sid$url))
  }
  if (!.is_num(sid)) {
    stop("`sid` must be a survey ID (numeric).", call. = FALSE)
  }
  url <- Sys.getenv("LIMESURVEY_URL")
  if (!nzchar(url)) {
    stop("No LimeSurvey URL given. Set LIMESURVEY_URL.", call. = FALSE)
  }
  .lsr_open_url(paste0(
    sub("/+$", "", url),
    "/index.php/",
    as.integer(sid)
  ))
}

.lsr_deployment <- function(
  action,
  sid,
  previous_sid,
  title,
  url,
  active_before,
  answers_before,
  test,
  base_url
) {
  structure(
    list(
      action = action,
      sid = as.integer(sid),
      previous_sid = previous_sid,
      title = title,
      url = url,
      active_before = active_before,
      answers_before = answers_before,
      test = test,
      base_url = base_url
    ),
    class = "lsr_deployment"
  )
}

#' @export
format.lsr_deployment <- function(x, ...) {
  paste0(
    "LimeSeed deployment: ",
    x$action,
    " | sid ",
    x$sid,
    if (!is.null(x$previous_sid)) {
      paste0(" | previous ", x$previous_sid)
    } else {
      ""
    },
    if (isTRUE(x$test)) " | test" else " | production"
  )
}

#' Print a deployment result
#' @param x An `lsr_deployment` object.
#' @param ... Additional arguments, currently ignored.
#' @export
print.lsr_deployment <- function(x, ...) {
  message(
    switch(
      x$action,
      create = "Created",
      import = "Imported",
      replace = "Replaced",
      "Deployed"
    ),
    " survey ",
    x$sid,
    " '",
    x$title,
    "' at ",
    x$url,
    "."
  )
  if (!is.null(x$previous_sid)) {
    message(
      "  Previous survey: ",
      x$previous_sid,
      " (active = ",
      x$active_before,
      ", answers = ",
      x$answers_before,
      ")."
    )
  }
  invisible(x)
}

.tsv_requested_sid <- function(tsv) {
  df <- utils::read.delim(
    tsv,
    header = TRUE,
    quote = "\"",
    comment.char = "",
    check.names = FALSE,
    colClasses = "character",
    na.strings = NULL
  )
  rows <- df[df$class == "S" & df$name == "sid", , drop = FALSE]
  if (nrow(rows) == 0L) "" else trimws(as.character(rows$text[[1L]] %||% ""))
}

.lsr_tsv_to_ls <- function(
  tsv,
  client,
  sid = NULL,
  test = TRUE,
  confirm_sid = NULL,
  open_ls = FALSE
) {
  if (!inherits(client, "lsr_client")) {
    stop("`client` must be an lsr_client object.", call. = FALSE)
  }
  if (!file.exists(tsv)) {
    stop("TSV file does not exist: ", tsv, call. = FALSE)
  }
  requested <- if (is.null(sid)) .tsv_requested_sid(tsv) else as.character(sid)
  in_file <- .tsv_requested_sid(tsv)
  if (nzchar(requested) && !identical(in_file, requested)) {
    stop("The TSV does not request survey ID ", requested, ".", call. = FALSE)
  }

  existing <- .lsr_surveys(client)
  plan <- .lsr_plan(requested, existing)
  previous <- NULL
  active_before <- NA_character_
  answers_before <- NA_integer_
  if (nzchar(requested) && requested %in% existing$sid) {
    old <- existing[existing$sid == requested, , drop = FALSE]
    active_before <- as.character(old$active[[1L]] %||% NA_character_)
    answers_before <- suppressWarnings(as.integer(
      old$answer_count[[1L]] %||% NA_integer_
    ))
    previous <- requested
  }
  if (identical(plan$action, "replace")) {
    if (!.lsr_confirm_replace(old, requested, confirm_sid)) {
      stop("Deployment cancelled. No survey was changed.", call. = FALSE)
    }
    plan$delete <- TRUE
  }
  if (isTRUE(plan$delete)) {
    .lsr_delete_survey(client, plan$target)
    if (plan$target %in% .lsr_surveys(client)$sid) {
      stop(
        "Survey ",
        plan$target,
        " still exists after deletion.",
        call. = FALSE
      )
    }
  }
  new_sid <- .lsr_import_survey(client, tsv)
  if (!is.null(plan$target) && as.character(new_sid) != plan$target) {
    cleanup <- tryCatch({
      .lsr_delete_survey(client, new_sid)
      "The unintended newly created survey was deleted."
    }, error = function(e) {
      paste0(
        "LimeSeed could not delete the unintended newly created survey ",
        new_sid, ": ",
        conditionMessage(e)
      )
    })
    stop(
      "LimeSurvey assigned survey ",
      new_sid,
      " instead of ",
      plan$target,
      ". The requested SID may already belong to a survey that is not visible ",
      "to this API user. Choose a different SID or set settings$sid to NULL to ",
      "create a new survey. ",
      cleanup,
      call. = FALSE
    )
  }
  after <- .lsr_surveys(client)
  row <- after[after$sid == as.character(new_sid), , drop = FALSE]
  title <- if (nrow(row)) {
    as.character(row$surveyls_title[[1L]])
  } else {
    NA_character_
  }
  url <- paste0(sub("/+$", "", client$url), "/index.php/", new_sid)
  result <- .lsr_deployment(
    plan$action,
    new_sid,
    previous,
    title,
    url,
    active_before,
    answers_before,
    test,
    client$url
  )
  if (isTRUE(open_ls)) {
    lsr_open_ls(result)
  }
  result
}

#' Deploy a LimeSurvey TSV through RemoteControl 2
#'
#' @param tsv LimeSurvey TSV path.
#' @param sid Optional target survey ID; otherwise read from the TSV.
#' @param test Use test mode. Defaults to `TRUE`.
#' @param confirm_sid Optional survey ID used as a non-interactive replacement
#'   confirmation. When `NULL`, the user is asked to type the existing SID.
#' @param open_ls Open the resulting survey in the default browser.
#' @return An `lsr_deployment` object.
#' @export
tsv_to_ls <- function(tsv, sid = NULL, test = TRUE, confirm_sid = NULL,
                      open_ls = FALSE) {
  client <- .lsr_connect()
  on.exit(.lsr_disconnect(client), add = TRUE)
  .lsr_tsv_to_ls(tsv, client, sid, test, confirm_sid, open_ls)
}

.lsr_seed_to_ls <- function(
  seed,
  client,
  test = TRUE,
  confirm_sid = NULL,
  write_sid = TRUE,
  open_ls = FALSE,
  tsv_file = NULL,
  question_options = list(),
  codebook = NULL,
  codebook_options = list()
) {
  if (!inherits(client, "lsr_client")) {
    stop("`client` must be an lsr_client object.", call. = FALSE)
  }
  raw <- seed
  seed <- load_seed(seed)
  target <- as.character(seed$settings$sid %||% "")
  if (is.null(tsv_file)) {
    tsv <- tempfile(fileext = ".tsv")
    on.exit(unlink(tsv), add = TRUE)
  } else {
    if (!is.character(tsv_file) || length(tsv_file) != 1L || !nzchar(tsv_file)) {
      stop("`tsv_file` must be NULL or a non-empty TSV file path.", call. = FALSE)
    }
    tsv <- tsv_file
  }
  seed_to_tsv(
    seed,
    tsv,
    test = test,
    question_options = question_options,
    codebook = codebook,
    codebook_options = codebook_options
  )
  result <- .lsr_tsv_to_ls(
    tsv,
    client,
    sid = if (nzchar(target)) target else NULL,
    test = test,
    confirm_sid = confirm_sid,
    open_ls = open_ls
  )
  sid_was_missing <- !nzchar(target)
  if (isTRUE(write_sid)) {
    path <- .seed_settings_path(raw)
    if (is.null(path)) {
      warning(
        "No seed file could be determined; the new ID was not written back.",
        call. = FALSE
      )
    } else {
      suppressMessages(lsr_set_seed_sid(seed, sid = result$sid, file = path))
      if (sid_was_missing) {
        message(
          "First deployment completed: LimeSurvey assigned sid ",
          result$sid,
          "."
        )
        message("Updated YAML settings$sid in ", path, ".")
      } else {
        message("Deployment completed using sid ", result$sid, ".")
      }
    }
  } else if (sid_was_missing) {
    message(
      "First deployment completed: LimeSurvey assigned sid ",
      result$sid,
      "."
    )
    message(
      "The assigned sid was not written back because `write_sid = FALSE`."
    )
  }
  result
}

#' Deploy a LimeSeed survey definition through RemoteControl 2
#'
#' @param seed Survey definition accepted by [load_seed()].
#' @param test Use test mode. Defaults to `TRUE`.
#' @param confirm_sid Optional survey ID used as a non-interactive replacement
#'   confirmation. When `NULL`, the user is asked to type the existing SID.
#' @param write_sid Write the assigned ID to `settings$sid`.
#' @param open_ls Open the resulting survey in the default browser.
#' @param tsv_file Optional path at which to retain the TSV used for deployment.
#'   When `NULL`, LimeSeed uses a temporary TSV and deletes it after deployment.
#' @param question_options Question option overrides.
#' @param codebook Optional codebook path.
#' @param codebook_options Codebook options.
#' @return An `lsr_deployment` object.
#' @export
seed_to_ls <- function(seed, test = TRUE, confirm_sid = NULL, write_sid = TRUE,
                       open_ls = FALSE, tsv_file = NULL,
                       question_options = list(), codebook = NULL,
                       codebook_options = list()) {
  client <- .lsr_connect()
  on.exit(.lsr_disconnect(client), add = TRUE)
  .lsr_seed_to_ls(
    seed, client, test, confirm_sid, write_sid, open_ls, tsv_file, question_options,
    codebook, codebook_options
  )
}
