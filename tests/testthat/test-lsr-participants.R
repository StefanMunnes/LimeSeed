lsr_participant_stub <- function() {
  state <- new.env(parent = emptyenv())
  state$calls <- list()
  state$participants <- list(
    list(
      tid = 1L,
      token = "token-one",
      participant_info = list(
        firstname = "Ada",
        lastname = "Lovelace",
        email = "ada@example.org",
        sample_group = "treatment"
      )
    ),
    list(
      tid = 2L,
      token = "token-two",
      participant_info = list(
        firstname = "Grace",
        lastname = "Hopper",
        email = "grace@example.org",
        sample_group = "control"
      )
    ),
    list(
      tid = 3L,
      token = "token-three",
      participant_info = list(
        firstname = "Katherine",
        lastname = "Johnson",
        email = "katherine@example.org",
        sample_group = "control"
      )
    )
  )
  rpc <- function(method, params = list(), simplify = FALSE) {
    state$calls[[length(state$calls) + 1L]] <- list(method = method, params = params)
    switch(
      method,
      activate_survey = list(status = "OK"),
      activate_tokens = list(status = "OK"),
      add_participants = lapply(seq_along(params[[3L]]), function(i) {
        c(list(tid = i, token = paste0("generated-", i)), params[[3L]][[i]])
      }),
      list_participants = {
        start <- params[[3L]]
        limit <- params[[4L]]
        unname(state$participants[seq.int(start + 1L, min(start + limit, length(state$participants)))])
      },
      invite_participants = list("1" = "OK", "2" = "OK"),
      get_summary = list(completed = 2L, incomplete = 1L, total = 3L),
      export_responses = jsonlite::base64_enc(charToRaw(
        paste0(
          "id;submitdate;startlanguage;top3[1];top3[2];top3[3]\n",
          "10;2026-12-02 10:13:02;de;sq;mi;trotz\n"
        )
      )),
      list(status = "Unexpected method", error_code = "ERR_INVALID_PARAMETERS")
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

test_that("activation helpers accept a deployment and pass documented RPC arguments", {
  stub <- lsr_participant_stub()
  deployment <- .lsr_deployment(
    "create", 123456L, NULL, "Test", "https://ls.example.org/index.php/123456",
    NA_character_, NA_integer_, TRUE, "https://ls.example.org"
  )

  expect_equal(.lsr_activate_survey(stub$client, deployment), 123456L)
  expect_equal(.lsr_activate_tokens(stub$client, deployment, "sample_group"), 123456L)
  expect_equal(stub$state$calls[[1L]]$method, "activate_survey")
  expect_equal(stub$state$calls[[1L]]$params[[2L]], 123456L)
  expect_equal(stub$state$calls[[2L]]$params[[3L]], "sample_group")
})

test_that("participant helpers serialize records and normalize returned fields", {
  stub <- lsr_participant_stub()
  input <- data.frame(
    firstname = "Ada",
    lastname = "Lovelace",
    email = "ada@example.org",
    sample_group = "treatment",
    stringsAsFactors = FALSE
  )

  added <- .lsr_add_participants(stub$client, 123456, input)

  expect_equal(added$token, "generated-1")
  expect_equal(added$sample_group, "treatment")
  expect_equal(stub$state$calls[[1L]]$params[[3L]][[1L]]$email, "ada@example.org")
  expect_error(.lsr_add_participants(stub$client, 123456, input[, "email", drop = FALSE]), "firstname")
})

test_that("participant listing paginates and flattens participant information", {
  stub <- lsr_participant_stub()

  participants <- .lsr_participants(
    stub$client,
    123456,
    unused = TRUE,
    attributes = "sample_group",
    page_size = 2L
  )

  expect_equal(nrow(participants), 3L)
  expect_equal(participants$firstname, c("Ada", "Grace", "Katherine"))
  expect_equal(participants$sample_group, c("treatment", "control", "control"))
  expect_equal(vapply(stub$state$calls, `[[`, character(1L), "method"), c(
    "list_participants", "list_participants"
  ))
  expect_true(stub$state$calls[[1L]]$params[[5L]])
})

test_that("fieldwork, invitation, and response export helpers return API data", {
  stub <- lsr_participant_stub()

  expect_equal(.lsr_survey_summary(stub$client, 123456)$completed, 2L)
  expect_equal(length(.lsr_invite_participants(stub$client, 123456, c(1, 2))), 2L)
  expect_equal(stub$state$calls[[1L]]$params[[3L]], "all")
  expect_true(stub$state$calls[[2L]]$params[[4L]])
  .lsr_invite_participants(stub$client, 123456, tid = 1, resend = TRUE)
  expect_false(stub$state$calls[[3L]]$params[[4L]])

  responses <- .lsr_export_responses(stub$client, 123456, completion = "complete")
  expect_equal(names(responses), c(
    "id", "submitdate", "startlanguage", "top3[1]", "top3[2]", "top3[3]"
  ))
  expect_equal(responses$id, 10L)
  expect_equal(responses$startlanguage, "de")
  expect_equal(responses[["top3[3]"]], "trotz")

  destination <- tempfile(fileext = ".csv")
  expect_equal(
    .lsr_export_responses(stub$client, 123456, file = destination),
    destination
  )
  expect_true(file.exists(destination))
  expect_match(readLines(destination)[[1L]], "top3\\[1\\]")
})

test_that("participant helpers validate inputs and surface LimeSurvey failure payloads", {
  stub <- lsr_participant_stub()
  expect_error(.lsr_activate_survey(stub$client, "not-a-sid"), "sid")
  expect_error(.lsr_activate_tokens(stub$client, 123456, c("", "attribute")), "attributes")
  expect_error(.lsr_participants(stub$client, 123456, page_size = 0L), "page_size")
  expect_error(.lsr_export_responses(stub$client, 123456, format = "invalid"), "arg")

  failing <- .lsr_client_new("endpoint", "url", "key", function(method, params = list(), simplify = FALSE) {
    list(status = "No permission", error_code = "ERR_NO_PERMISSION")
  })
  expect_error(.lsr_survey_summary(failing, 123456), "ERR_NO_PERMISSION")
})