test_that("dual and two-axis array suffixes round trip through YAML and TSV", {
  for (type in c("array dual scale", "array text", "array numbers")) {
    seed <- bilingual_seed()
    q <- list(type = type, questionTexts = list(de = "Frage", en = "Question"))
    if (type == "array dual scale") {
      q$subquestions <- list(SQ1 = list(de = "Zeile", en = "Row"))
      q$answerOptions <- list(
        A1_0 = list(de = "Erste", en = "First"),
        A1_1 = list(de = "Zweite", en = "Second")
      )
      expected_class <- "A"
      expected_name <- c("A1", "A1")
    } else {
      q$subquestions <- list(
        SQ1_y = list(subquestionTexts = list(de = "Zeile", en = "Row"), mandatory = "Y"),
        SQ1_x = list(de = "Spalte", en = "Column")
      )
      expected_class <- "SQ"
      expected_name <- c("SQ1", "SQ1")
    }
    seed$structure$grp1$q1 <- q
    yaml_file <- tempfile(fileext = ".yaml")
    tsv <- tempfile(fileext = ".tsv")
    yaml::write_yaml(seed, yaml_file)
    suppressMessages(seed_to_tsv(yaml_file, tsv))
    df <- .read_limesurvey_tsv(tsv)
    rows <- df[df$class == expected_class & df$language == "de", , drop = FALSE]
    expect_equal(rows$name, expected_name, info = type)
    expect_equal(rows$type.scale, c("0", "1"), info = type)
    expect_equal(length(unique(rows$id)), if (expected_class == "SQ") 2L else 1L)
    imported <- suppressMessages(tsv_to_seed(tsv))
    actual <- imported$structure$Gruppe$q1
    if (type == "array dual scale") {
      expect_equal(actual$answerOptions, q$answerOptions)
    } else {
      expect_equal(actual$subquestions, q$subquestions)
      expect_null(actual$answerOptions)
    }
    output <- tempfile(fileext = ".yaml")
    suppressMessages(tsv_to_seed(tsv, output))
    result <- load_seed(output)
    issues <- collect_issues(result, resolve_settings(result$settings))
    expect_false(any(vapply(issues, function(i) i$severity == "error", logical(1))))
  }
})

test_that("legacy arrays and explicit scale metadata remain supported", {
  seed <- array_seed()
  seed$structure$grp1$q1$type <- "array text"
  df <- suppressMessages(build_lsdf(seed))
  rows <- df[df$class == "SQ", , drop = FALSE]
  expect_equal(rows$name, c("sq1", "sq2", "1", "2"))
  expect_equal(rows$type.scale, c("0", "0", "1", "1"))
  expect_equal(length(unique(rows$id)), 4L)
  expect_false(any(df$class == "A"))

  seed$structure$grp1$q1$type <- "array dual scale"
  seed$structure$grp1$q1$answerOptions <- list(A1 = list(optionTexts = "Second", type.scale = "1"))
  df <- suppressMessages(build_lsdf(seed))
  expect_equal(df$type.scale[df$class == "A"], "1")
  expect_equal(df$name[df$class == "A"], "A1")
})

test_that("validation rejects collisions and conflicting scale metadata", {
  seed <- array_seed()
  seed$structure$grp1$q1$type <- "array text"
  seed$structure$grp1$q1$answerOptions <- NULL
  seed$structure$grp1$q1$subquestions <- list(SQ1_y = "Row", SQ1_x = "Column", SQ1 = "Duplicate row")
  issues <- collect_issues(seed, resolve_settings(seed$settings))
  expect_true(any(vapply(issues, function(i) grepl("Duplicate TSV codes", i$message), logical(1))))
  seed$structure$grp1$q1$subquestions <- list(SQ1_y = "Row", SQ1_x = list(subquestionTexts = "Column", type.scale = "0"))
  issues <- collect_issues(seed, resolve_settings(seed$settings))
  expect_true(any(vapply(issues, function(i) grepl("Conflicting type.scale", i$message), logical(1))))
  seed$structure$grp1$q1$subquestions <- list(SQ1_y = "Row")
  issues <- collect_issues(seed, resolve_settings(seed$settings))
  expect_true(any(vapply(issues, function(i) grepl("both X and Y", i$message), logical(1))))
})

test_that("question templates show the scale and axis conventions", {
  dual <- .lst_question_template("1")
  text <- .lst_question_template(";")
  expect_equal(names(dual$answerOptions), c("A1_0", "A1_1"))
  expect_equal(names(text$subquestions), c("SQ1_y", "SQ1_x"))
  expect_null(text$answerOptions)
})