lsr_stub_client <- function(surveys = list(), next_sid = 900000L, hidden_sids = character()) {
  state <- new.env(parent = emptyenv())
  state$surveys <- surveys
  state$next_sid <- next_sid
  state$hidden_sids <- as.character(hidden_sids)
  state$calls <- character()
  rpc <- function(method, params = list(), simplify = FALSE) {
    state$calls <- c(state$calls, method)
    switch(
      method,
      get_session_key = "stub-key",
      release_session_key = list(status = "OK"),
      list_surveys = {
        rows <- lapply(state$surveys, function(s) {
          data.frame(
            sid = s$sid,
            surveyls_title = s$title,
            active = s$active %||% "N",
            stringsAsFactors = FALSE
          )
        })
        if (length(rows) == 0L) {
          data.frame(
            sid = character(),
            surveyls_title = character(),
            active = character()
          )
        } else {
          do.call(rbind, rows)
        }
      },
      get_survey_properties = list(response_count = 3L),
      delete_survey = {
        id <- as.character(params[[2L]])
        state$surveys <- Filter(
          function(s) !identical(s$sid, id),
          state$surveys
        )
        list(status = "OK")
      },
      import_survey = {
        payload <- rawToChar(jsonlite::base64_dec(params[[2L]]))
        df <- read.delim(
          text = payload,
          header = TRUE,
          quote = "\"",
          check.names = FALSE,
          colClasses = "character",
          na.strings = NULL
        )
        rows <- df[df$class == "S" & df$name == "sid", , drop = FALSE]
        requested <- if (nrow(rows) && nzchar(rows$text[[1L]])) {
          rows$text[[1L]]
        } else {
          NA_character_
        }
        known <- vapply(state$surveys, `[[`, character(1), "sid")
        if (
          !is.na(requested) &&
            !(requested %in% c(known, state$hidden_sids))
        ) {
          new_id <- requested
        } else {
          state$next_sid <- state$next_sid + 1L
          new_id <- as.character(state$next_sid)
        }
        sl <- df[df$class == "SL" & df$name == "surveyls_title", , drop = FALSE]
        state$surveys <- c(
          state$surveys,
          list(list(
            sid = new_id,
            title = if (nrow(sl)) sl$text[[1L]] else NA_character_,
            active = "N"
          ))
        )
        as.integer(new_id)
      }
    )
  }
  list(
    client = .lsr_client_new(
      "https://ls.example.org/index.php/admin/remotecontrol",
      "https://ls.example.org",
      "stub-key",
      rpc
    ),
    state = state
  )
}

deploy_seed_file <- function(extra = character()) {
  f <- tempfile(fileext = ".yaml")
  writeLines(
    c(
      "settings:",
      "  language: en",
      "  titles: Employee survey 2026",
      extra,
      "structure:",
      "  G1:",
      "    Q1:",
      "      type: radio",
      "      questionTexts: Choose one",
      "      answerOptions:",
      "        \"1\": Yes",
      "        \"2\": No"
    ),
    f
  )
  f
}

test_that("seed_to_ls creates and writes one sid by defaulting to test mode", {
  f <- deploy_seed_file()
  stub <- lsr_stub_client()
  result <- .lsr_seed_to_ls(f, stub$client)
  expect_s3_class(result, "lsr_deployment")
  expect_true(result$test)
  expect_equal(result$sid, 900001L)
  expect_equal(yaml::read_yaml(f)$settings$sid, 900001L)
})

test_that("test deployment replaces an existing survey after SID confirmation", {
  f <- deploy_seed_file("  sid: 534532")
  stub <- lsr_stub_client(list(list(
    sid = "534532",
    title = "Employee survey 2026",
    active = "N"
  )))
  result <- with_mocked_bindings(
    .lsr_confirm_replace = function(row, sid, confirm_sid = NULL) TRUE,
    .lsr_seed_to_ls(f, stub$client),
    .package = "LimeSeed"
  )
  expect_equal(result$action, "replace")
  expect_equal(result$sid, 534532L)
  expect_true("delete_survey" %in% stub$state$calls)
  expect_equal(yaml::read_yaml(f)$settings$sid, 534532L)
})

test_that("production replacement requires interactive or explicit SID confirmation", {
  f <- deploy_seed_file("  sid: 534532")
  stub <- lsr_stub_client(list(list(
    sid = "534532",
    title = "Employee survey 2026",
    active = "Y"
  )))
  expect_error(.lsr_seed_to_ls(f, stub$client, test = FALSE), "Deployment cancelled")
  result <- .lsr_seed_to_ls(f, stub$client, test = FALSE, confirm_sid = 534532)
  expect_equal(result$action, "replace")
  expect_equal(result$previous_sid, "534532")
  expect_equal(result$active_before, "Y")
  expect_equal(result$answers_before, 3L)
})

test_that("wrong non-interactive SID confirmation cancels before deletion", {
  f <- deploy_seed_file("  sid: 534532")
  stub <- lsr_stub_client(list(list(
    sid = "534532",
    title = "Employee survey 2026",
    active = "N"
  )))
  expect_error(
    .lsr_seed_to_ls(f, stub$client, confirm_sid = 999999),
    "Deployment cancelled"
  )
  expect_false("delete_survey" %in% stub$state$calls)
})

test_that("lsr deployment works with a plain TSV", {
  tsv <- tempfile(fileext = ".tsv")
  suppressMessages(seed_to_tsv(radio_seed(), tsv))
  stub <- lsr_stub_client()
  result <- .lsr_tsv_to_ls(tsv, stub$client)
  expect_equal(result$action, "create")
  expect_equal(result$sid, 900001L)
})

test_that("public deployment can connect automatically", {
  f <- deploy_seed_file()
  stub <- lsr_stub_client()
  result <- with_mocked_bindings(
    .lsr_connect = function() stub$client,
    .lsr_disconnect = function(client) invisible(TRUE),
    seed_to_ls(f),
    .package = "LimeSeed"
  )
  expect_equal(result$sid, 900001L)
  expect_equal(yaml::read_yaml(f)$settings$sid, 900001L)
})

test_that("seed_to_ls retains a requested TSV side product", {
  f <- deploy_seed_file()
  tsv <- tempfile(fileext = ".tsv")
  stub <- lsr_stub_client()

  result <- .lsr_seed_to_ls(f, stub$client, tsv_file = tsv)

  expect_equal(result$sid, 900001L)
  expect_true(file.exists(tsv))
  expect_equal(.tsv_requested_sid(tsv), "")
  expect_match(readLines(tsv, n = 1L), "class")
})

test_that("seed_to_ls validates a requested TSV side-product path", {
  f <- deploy_seed_file()
  stub <- lsr_stub_client()

  expect_error(
    .lsr_seed_to_ls(f, stub$client, tsv_file = ""),
    "tsv_file"
  )
})

test_that("a hidden server-side SID collision is reported and cleaned up", {
  f <- deploy_seed_file("  sid: 534532")
  stub <- lsr_stub_client(hidden_sids = "534532")

  expect_error(
    .lsr_seed_to_ls(f, stub$client),
    "not visible to this API user"
  )
  expect_true("import_survey" %in% stub$state$calls)
  expect_true("delete_survey" %in% stub$state$calls)
  expect_length(stub$state$surveys, 0L)
})

test_that("seed_to_ls retains the stored sid in its TSV side product", {
  f <- deploy_seed_file("  sid: 534532")
  tsv <- tempfile(fileext = ".tsv")
  stub <- lsr_stub_client(surveys = list(
    list(sid = "534532", title = "Employee survey 2026", active = "N")
  ))

  with_mocked_bindings(
    .lsr_confirm_replace = function(row, sid, confirm_sid = NULL) TRUE,
    .lsr_seed_to_ls(f, stub$client, tsv_file = tsv)
  )

  expect_equal(.tsv_requested_sid(tsv), "534532")
})

