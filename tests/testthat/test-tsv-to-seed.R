test_that("tsv_to_seed reconstructs multilingual survey content", {
  seed <- bilingual_seed()
  seed$structure$grp1$q1$hide_tip <- 1
  file <- tempfile(fileext = ".tsv")
  suppressMessages(write_lsdf(build_lsdf(seed), file))

  output <- tempfile(fileext = ".yaml")
  imported <- suppressMessages(tsv_to_seed(tsv = file, seed = output))

  expect_true(file.exists(output))
  expect_equal(imported$settings$language, "de")
  expect_equal(imported$settings$additional_languages, "en")
  expect_equal(imported$settings$titles$en, "English survey")
  expect_equal(imported$structure$Gruppe$groupOptions$titles$de, "Gruppe")
  expect_equal(imported$structure$Gruppe$groupOptions$titles$en, "Group")
  expect_equal(imported$structure$Gruppe$q1$type, "radio")
  expect_equal(imported$structure$Gruppe$q1$questionTexts$en, "Question")
  expect_equal(imported$structure$Gruppe$q1$answerOptions[["1"]]$en, "Yes")
  expect_equal(imported$structure$Gruppe$q1$hide_tip, "1")
  issues <- collect_issues(imported, resolve_settings(imported$settings))
  expect_false(any(vapply(issues, function(x) x$severity == "error", logical(1L))))
})

test_that("tsv_to_seed returns an R seed list when no output is supplied", {
  file <- tempfile(fileext = ".tsv")
  suppressMessages(write_lsdf(build_lsdf(radio_seed()), file))

  imported <- suppressMessages(tsv_to_seed(tsv = file))

  expect_type(imported, "list")
  expect_setequal(names(imported), c("settings", "structure"))
  expect_equal(imported$settings$language, "de")
  expect_equal(imported$settings$titles, "Radio survey")
  expect_equal(imported$structure$grp1$q1$type, "radio")
  expect_equal(imported$structure$grp1$groupOptions$titles, "grp1")
  expect_equal(imported$structure$grp1$q1$questionTexts, "Choose one")
  expect_equal(imported$structure$grp1$q1$answerOptions[["1"]], "Yes")
})

test_that("tsv_to_seed reconstructs subquestion metadata and quotas", {
  seed <- array_seed()
  seed$quota <- list(
    quota_a = list(
      limit = 10L,
      members = list(q1 = "1"),
      messageTexts = list(de = "Full"),
      urls = list(de = "https://example.invalid/full")
    )
  )
  file <- tempfile(fileext = ".tsv")
  suppressMessages(write_lsdf(build_lsdf(seed), file))

  output <- tempfile(fileext = ".yaml")
  imported <- suppressMessages(tsv_to_seed(tsv = file, seed = output))
  q1 <- imported$structure$grp1$q1

  expect_equal(q1$subquestions$sq1, "Item 1")
  expect_equal(q1$subquestions$sq2$subquestionTexts, "Item 2")
  expect_equal(q1$subquestions$sq2$mandatory, "Y")
  expect_equal(q1$answerOptions[["2"]], "High")
  expect_equal(imported$quota$quota_a$limit, 10L)
  expect_equal(imported$quota$quota_a$members$q1, "1")
  expect_equal(imported$quota$quota_a$messageTexts, "Full")
  issues <- collect_issues(imported, resolve_settings(imported$settings))
  expect_false(any(vapply(issues, function(x) x$severity == "error", logical(1L))))
})

test_that("tsv_to_seed writes combined, folder, and named-vector outputs", {
  file <- tempfile(fileext = ".tsv")
  suppressMessages(write_lsdf(build_lsdf(radio_seed()), file))

  combined <- tempfile(fileext = ".yaml")
  expect_invisible(suppressMessages(tsv_to_seed(tsv = file, seed = combined)))
  expect_true(file.exists(combined))
  expect_equal(load_seed(combined)$structure$grp1$q1$type, "radio")

  split <- tempfile("imported-seed-")
  expect_invisible(suppressMessages(tsv_to_seed(tsv = file, seed = split)))
  expect_true(dir.exists(split))
  expect_true(file.exists(file.path(split, "settings.yml")))
  expect_true(file.exists(file.path(split, "structure.yml")))

  quota_file <- tempfile(fileext = ".tsv")
  suppressMessages(write_lsdf(build_lsdf(quota_seed()), quota_file))
  separate <- c(
    settings = tempfile(fileext = ".yml"),
    structure = tempfile(fileext = ".yaml"),
    quota = tempfile(fileext = ".yml")
  )
  expect_invisible(suppressMessages(tsv_to_seed(quota_file, separate)))
  expect_true(all(file.exists(separate)))
  expect_equal(yaml::read_yaml(separate[["settings"]])$language, "de")
  expect_true("grp1" %in% names(yaml::read_yaml(separate[["structure"]])))
  expect_true("quota_a" %in% names(yaml::read_yaml(separate[["quota"]])))
})

test_that("tsv_to_seed reports malformed inputs", {
  expect_error(
    tsv_to_seed(tempfile(fileext = ".tsv"), tempfile(fileext = ".yaml")),
    "does not exist"
  )

  file <- tempfile(fileext = ".tsv")
  writeLines("class\tname\ttext", file)
  expect_error(
    tsv_to_seed(file, tempfile(fileext = ".yaml")),
    "missing required column"
  )
})

test_that("tsv_to_seed validates seed output specifications", {
  file <- tempfile(fileext = ".tsv")
  suppressMessages(write_lsdf(build_lsdf(radio_seed()), file))

  expect_error(
    tsv_to_seed(file, c("settings.yml", "structure.yml")),
    "unnamed seed"
  )
  expect_error(
    tsv_to_seed(file, c(questions = tempfile(fileext = ".yml"))),
    "settings.*structure.*quota"
  )
  expect_error(
    tsv_to_seed(file, tempfile(fileext = ".txt")),
    "must end in .yml or .yaml"
  )
  expect_warning(
    tsv_to_seed(
      file,
      c(quota = tempfile(fileext = ".yml"))
    ),
    "no quota definitions"
  )
})

test_that("missing titles are replaced for single and multiple languages", {
  for (seed in list(radio_seed(), bilingual_seed())) {
    df <- suppressMessages(build_lsdf(seed))
    df$text[df$class == "SL" & df$name == "surveyls_title"] <- ""
    file <- tempfile(fileext = ".tsv")
    suppressMessages(write_lsdf(df, file))
    expect_warning(
      imported <- suppressMessages(tsv_to_seed(file)),
      "no survey title"
    )
    title <- imported$settings$titles
    if (is.list(title)) title <- title[[imported$settings$language]]
    expect_identical(title, "Imported survey")
  }
})

test_that("output paths cannot silently retain stale quotas or collide", {
  file <- tempfile(fileext = ".tsv")
  suppressMessages(write_lsdf(build_lsdf(radio_seed()), file))
  folder <- tempfile()
  dir.create(folder)
  quota <- file.path(folder, "quota.yml")
  writeLines("old: quota", quota)
  expect_error(suppressMessages(tsv_to_seed(file, folder)), "existing quota file")
  expect_identical(readLines(quota), "old: quota")
  expect_false(file.exists(file.path(folder, "settings.yml")))

  target <- tempfile(fileext = ".yml")
  expect_error(
    suppressMessages(tsv_to_seed(file, c(settings = target, structure = target))),
    "distinct output paths"
  )
  expect_false(file.exists(target))
})

test_that("dual-scale keys round trip without scale metadata", {
  seed <- array_seed()
  seed$structure$grp1$q1$type <- "array dual scale"
  df <- suppressMessages(build_lsdf(seed))
  answers <- which(df$class == "A")
  df$name[answers[2L]] <- df$name[answers[1L]]
  df$type.scale[answers[2L]] <- "1"
  file <- tempfile(fileext = ".tsv")
  suppressMessages(write_lsdf(df, file))
  output <- tempfile(fileext = ".yaml")
  imported <- suppressMessages(tsv_to_seed(file, output))
  answers <- imported$structure$grp1$q1$answerOptions
  expect_equal(names(answers), c("1_0", "1_1"))
  expect_equal(answers[["1_0"]], "Low")
  expect_equal(answers[["1_1"]], "High")
  expect_equal(load_seed(output)$structure$grp1$q1$answerOptions, answers)
  exported <- suppressMessages(build_lsdf(load_seed(output)))
  exported <- exported[exported$class == "A", , drop = FALSE]
  expect_equal(exported$name, c("1", "1"))
  expect_equal(exported$type.scale, c("0", "1"))

  df$type.scale[df$class == "Q"] <- ";"
  df$type.scale[which(df$class == "SQ")[2L]] <- "1"
  df <- df[df$class != "A", , drop = FALSE]
  suppressMessages(write_lsdf(df, file))
  imported <- suppressMessages(tsv_to_seed(file))
  expect_equal(names(imported$structure$grp1$q1$subquestions), c("sq1_y", "sq2_x"))
  expect_null(imported$structure$grp1$q1$answerOptions)
})

test_that("written output reports each absolute file path", {
  file <- tempfile(fileext = ".tsv")
  suppressMessages(write_lsdf(build_lsdf(quota_seed()), file))
  output <- tempfile(fileext = ".yaml")
  expect_message(tsv_to_seed(file, output), normalizePath(output, winslash = "/", mustWork = FALSE), fixed = TRUE)

  folder <- tempfile()
  messages <- character()
  withCallingHandlers(tsv_to_seed(file, folder), message = function(m) {
    messages <<- c(messages, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  for (component in c("settings", "structure", "quota")) {
    path <- normalizePath(file.path(folder, paste0(component, ".yml")), winslash = "/")
    expect_true(any(grepl(path, messages, fixed = TRUE)))
  }

  paths <- c(settings = tempfile(fileext = ".yml"), structure = tempfile(fileext = ".yml"))
  messages <- character()
  withCallingHandlers(tsv_to_seed(file, paths), message = function(m) {
    messages <<- c(messages, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  for (path in paths) {
    expect_true(any(grepl(normalizePath(path, winslash = "/"), messages, fixed = TRUE)))
  }
})

test_that("group names with spaces and duplicate or missing names are handled", {
  seed <- radio_seed()
  seed$structure <- list(
    first = c(list(groupOptions = list(titles = "A group")), seed$structure$grp1),
    second = list(groupOptions = list(titles = "A group")),
    third = list(groupOptions = list(titles = "Third"))
  )
  df <- suppressMessages(build_lsdf(seed))
  df$name[which(df$class == "G")[3L]] <- ""
  file <- tempfile(fileext = ".tsv")
  output <- tempfile(fileext = ".yaml")
  suppressMessages(write_lsdf(df, file))
  warnings <- character()
  imported <- withCallingHandlers(suppressMessages(tsv_to_seed(file, output)), warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  expect_equal(names(imported$structure), c("A group", "A group_2", "group_3"))
  expect_length(warnings, 2L)
  expect_equal(names(load_seed(output)$structure), names(imported$structure))
})
