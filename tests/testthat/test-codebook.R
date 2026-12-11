test_that("codebook language discovery splits additional languages", {
  seed <- bilingual_seed()
  seed$settings$additional_languages <- "en fr"
  seed$settings$titles$fr <- "Enquete francaise"

  df <- suppressMessages(build_lsdf(seed))

  expect_equal(
    LimeSeed:::.available_codebook_languages(df),
    c("de", "en", "fr")
  )
})


test_that("codebook body groups multilingual structural rows together", {
  df <- suppressMessages(build_lsdf(bilingual_seed()))
  fields <- LimeSeed:::.codebook_fields(
    c("text", "type/scale", "mandatory", "hidden")
  )
  df$hidden[df$class == "Q" & df$name == "q1"] <- "1"

  body <- LimeSeed:::.generate_qmd_body(
    df,
    target_langs = c("de", "en"),
    fields = fields,
    mode = "render"
  )

  body_trim <- trimws(body)

  expect_equal(sum(grepl("^## Group: Gruppe$", body)), 1L)
  expect_equal(sum(grepl("^### q1$", body)), 1L)
  expect_true(any(grepl("\\*\\*\\[en\\]\\*\\* Group", body)))
  expect_true(any(body_trim == "**Question text:**"))
  expect_true(any(body == "  **[de]** Frage  "))
  expect_true(any(body == "  **[en]** Question  "))
  expect_true(any(body_trim == "**Type:** radio"))
  expect_true(any(body_trim == "**Hidden:** 1"))
  expect_true(any(body_trim == "**Answer options:**"))
  expect_true(any(body == "  **1**  "))
  expect_true(any(body == "    **[de]** Ja  "))
  expect_true(any(body == "    **[en]** Yes  "))
  expect_false(any(body_trim == "**Filter:** 1"))
  expect_false(any(grepl("^- \\*\\*", body)))
  expect_false(any(grepl("<table", body, fixed = TRUE)))
})


test_that("codebook labels non-default relevance as Filter", {
  df <- suppressMessages(build_lsdf(radio_seed("de")))
  df$relevance[df$class == "Q" & df$name == "q1"] <- "age > 18"

  body <- LimeSeed:::.generate_qmd_body(
    df,
    target_langs = "de",
    fields = LimeSeed:::.codebook_fields(NULL),
    mode = "render"
  )

  expect_true(any(trimws(body) == "**Filter:** age > 18"))
})


test_that("group descriptions and filters are printed independently of question fields", {
  seed <- bilingual_seed()
  seed$structure$grp1$groupOptions$descriptions <- list(
    de = "<strong>Beschreibung</strong>", en = "Description"
  )
  seed$structure$grp1$groupOptions$relevance <- "age >= 18"
  df <- suppressMessages(build_lsdf(seed))

  body <- LimeSeed:::.generate_qmd_body(
    df, c("de", "en"), LimeSeed:::.codebook_fields(character()), "remove"
  )
  question <- match("### q1", body)
  group <- body[seq_len(question - 1L)]

  expect_true(any(group == "**Description:**"))
  expect_true(any(group == "  **[de]** Beschreibung  "))
  expect_true(any(group == "  **[en]** Description  "))
  expect_equal(sum(group == "**Filter:** age >= 18"), 1L)
  expect_false(any(grepl("Question text", body, fixed = TRUE)))

  single <- LimeSeed:::.generate_qmd_body(
    df, "en", LimeSeed:::.codebook_fields(NULL), "render"
  )
  expect_true(any(single == "**Description:** Description"))
  expect_true(any(single == "**Filter:** age >= 18"))
  expect_false(any(grepl("Beschreibung", single, fixed = TRUE)))
})


test_that("empty group descriptions and default or missing filters are omitted", {
  df <- suppressMessages(build_lsdf(minimal_seed()))
  for (input in list(df, df[, setdiff(names(df), "relevance"), drop = FALSE])) {
    body <- LimeSeed:::.generate_qmd_body(
      input, "de", LimeSeed:::.codebook_fields(NULL), "render"
    )
    expect_false(any(grepl("**Description:**", body, fixed = TRUE)))
    expect_false(any(grepl("**Filter:**", body, fixed = TRUE)))
  }
})


test_that("codebook body formats subquestions as indented content blocks", {
  df <- suppressMessages(build_lsdf(array_seed("de")))
  body <- LimeSeed:::.generate_qmd_body(
    df,
    target_langs = "de",
    fields = LimeSeed:::.codebook_fields(NULL),
    mode = "render"
  )

  body_trim <- trimws(body)

  expect_equal(sum(grepl("^### q1$", body)), 1L)
  expect_true(any(body_trim == "**Type:** array"))
  expect_true(any(body_trim == "**Subquestions:**"))
  expect_true(any(body == "  **sq1:** Item 1  "))
})


test_that("fields replaces defaults with requested non-empty fields", {
  fields <- LimeSeed:::.codebook_fields(
    c("mandatory", "hidden", "")
  )

  expect_equal(
    unname(fields),
    c("mandatory", "hidden")
  )
  expect_equal(
    names(fields),
    c("Mandatory", "Hidden")
  )
})


test_that("NULL fields uses the fixed defaults", {
  expect_equal(
    unname(LimeSeed:::.codebook_fields(NULL)),
    c("type.scale", "relevance", "text", "help")
  )
})


test_that("an explicit empty fields vector selects no fields", {
  expect_equal(
    LimeSeed:::.codebook_fields(character()),
    stats::setNames(character(), character())
  )
})


test_that("named fields control printed codebook labels", {
  df <- suppressMessages(build_lsdf(radio_seed("de")))
  df$relevance[df$class == "Q" & df$name == "q1"] <- "age > 18"

  body <- LimeSeed:::.generate_qmd_body(
    df,
    target_langs = "de",
    fields = LimeSeed:::.codebook_fields(c("Eligibility" = "relevance")),
    mode = "render"
  )

  expect_true(any(trimws(body) == "**Eligibility:** age > 18"))
  expect_false(any(trimws(body) == "**Filter:** age > 18"))
  expect_false(any(trimws(body) == "**Type:** radio"))
  expect_false(any(trimws(body) == "**Question text:**"))
})


test_that("codebook filter removes hidden questions with descendants", {
  df <- suppressMessages(build_lsdf(array_seed("de")))
  df$hidden[df$class == "Q" & df$name == "q1"] <- "1"

  filtered <- LimeSeed:::.filter_codebook_df(df, rm_hidden = TRUE)

  expect_false(any(filtered$class %in% c("Q", "SQ", "A")))
  expect_true(any(filtered$class == "G"))
})


test_that("codebook filter removes requested variables with descendants", {
  df <- suppressMessages(build_lsdf(radio_seed("de")))

  filtered <- LimeSeed:::.filter_codebook_df(df, rm_hidden = FALSE, rm_vars = "q1")

  expect_false(any(filtered$class %in% c("Q", "A")))
  expect_true(any(filtered$class == "G"))
})


test_that("codebook text processing preserves HTML but removes scripts", {
  html <- "<strong>Hello</strong><script>alert('x')</script><em>World</em>"

  expect_equal(
    LimeSeed:::.process_text(html, "render"),
    "<strong>Hello</strong><em>World</em>"
  )
  expect_equal(
    LimeSeed:::.process_text(html, "remove"),
    "HelloWorld"
  )
})


test_that("codebook rejects output files without extension", {
  df <- suppressMessages(build_lsdf(minimal_seed()))

  expect_error(
    LimeSeed::render_codebook(df, output_file = "survey"),
    "must include a file extension"
  )
})


test_that("codebook preserves primary-language fallback text from build_lsdf", {
  df <- suppressMessages(build_lsdf(bilingual_seed()))

  body <- LimeSeed:::.generate_qmd_body(
    df,
    target_langs = "en",
    fields = LimeSeed:::.codebook_fields(NULL),
    mode = "render"
  )

  body_text <- paste(body, collapse = "\n")
  expect_match(body_text, "Question")
  expect_match(body_text, "Yes")
  expect_match(body_text, "Nein")
})


test_that("choice block includes relevance when present", {
  df <- suppressMessages(build_lsdf(array_seed("de")))
  df$relevance[df$class == "SQ" & df$name == "sq1"] <- "q0 == 1"

  body <- LimeSeed:::.generate_qmd_body(
    df,
    target_langs = "de",
    fields = LimeSeed:::.codebook_fields(NULL),
    mode = "render"
  )

  body_text <- paste(body, collapse = "\n")
  expect_match(body_text, "q0 == 1", fixed = TRUE)
})


test_that("markdown hard breaks are added to each physical line", {
  expect_equal(
    LimeSeed:::.markdown_hardbreak("a\nb"),
    "a  \nb  "
  )
})


test_that("seed_to_codebook accepts a list, YAML file, or YAML folder", {
  dir <- tempfile("codebook-seeds-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  seed <- minimal_seed("en")
  seed_file <- file.path(dir, "survey.yml")
  folder <- file.path(dir, "survey")
  dir.create(folder)
  yaml::write_yaml(seed, seed_file)
  yaml::write_yaml(seed$settings, file.path(folder, "settings.yml"))
  yaml::write_yaml(seed$structure, file.path(folder, "structure.yml"))
  local_mocked_bindings(
    render_codebook = function(df, output_file, ...) {
      stopifnot(is.data.frame(df))
      output_file
    },
    .package = "LimeSeed"
  )

  for (input in list(seed, seed_file, folder)) {
    expect_equal(suppressMessages(seed_to_codebook(input, "out.html")), "out.html")
  }
})


test_that("render_codebook rejects seeds and missing TSV files", {
  seed_file <- tempfile(fileext = ".yml")
  yaml::write_yaml(minimal_seed(), seed_file)
  on.exit(unlink(seed_file), add = TRUE)

  expect_error(render_codebook(minimal_seed()), "seed_to_codebook", fixed = TRUE)
  expect_error(render_codebook(seed_file), "seed_to_codebook", fixed = TRUE)
  expect_error(render_codebook(dirname(seed_file)), "seed_to_codebook", fixed = TRUE)
  expect_error(render_codebook(tempfile(fileext = ".tsv")), "TSV file does not exist")
  expect_error(render_codebook(NA_character_), "compiled LimeSurvey")
})


test_that("seed_to_codebook validates seeds by default and can skip validation", {
  seed <- radio_seed()
  seed$structure$grp1$q1$answerOptions <- NULL
  local_mocked_bindings(
    render_codebook = function(df, output_file, ...) output_file,
    .package = "LimeSeed"
  )

  expect_error(
    suppressMessages(seed_to_codebook(seed, "out.html")),
    "error"
  )
  expect_equal(
    suppressMessages(seed_to_codebook(seed, "out.html", validate = FALSE)),
    "out.html"
  )
})


test_that("seed_to_tsv forwards its compiled data to the renderer", {
  file <- tempfile(fileext = ".tsv")
  on.exit(unlink(file), add = TRUE)
  captured <- new.env(parent = emptyenv())
  local_mocked_bindings(
    render_codebook = function(df, output_file, ...) {
      captured$df <- df
      captured$output_file <- output_file
      captured$options <- list(...)
      invisible(output_file)
    },
    .package = "LimeSeed"
  )

  result <- suppressMessages(seed_to_tsv(
    minimal_seed(), file, codebook = "report.html",
    codebook_options = list(lang = "de")
  ))
  expect_true(file.exists(file))
  expect_equal(captured$df, result)
  expect_equal(captured$output_file, "report.html")
  expect_equal(captured$options$lang, "de")
})


test_that("render_codebook renders compiled data and TSV files", {
  skip_if_not(quarto::quarto_available())
  dir <- tempfile("codebook-test-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  df <- suppressMessages(build_lsdf(minimal_seed()))
  tsv <- file.path(dir, "survey.tsv")
  suppressMessages(write_lsdf(df, tsv))

  for (input in list(df, tsv)) {
    output <- tempfile(tmpdir = dir, fileext = ".html")
    expect_equal(render_codebook(input, output_file = output), output)
    expect_true(file.exists(output))
  }
  output <- file.path(dir, "seed.html")
  expect_equal(suppressMessages(seed_to_codebook(minimal_seed(), output)), output)
  expect_true(file.exists(output))
})


test_that("rendered codebooks include group descriptions and filters from data and TSV", {
  skip_if_not(quarto::quarto_available())
  dir <- tempfile("codebook-group-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  seed <- bilingual_seed()
  seed$structure$grp1$groupOptions$descriptions <- list(
    de = "Gruppenbeschreibung", en = "Group description"
  )
  seed$structure$grp1$groupOptions$relevance <- "age >= 18"
  df <- suppressMessages(build_lsdf(seed))
  tsv <- file.path(dir, "survey.tsv")
  suppressMessages(write_lsdf(df, tsv))

  for (input in list(df, tsv)) {
    output <- tempfile(tmpdir = dir, fileext = ".html")
    render_codebook(input, output_file = output, fields = character())
    html <- paste(readLines(output, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    expect_match(html, "Gruppenbeschreibung", fixed = TRUE)
    expect_match(html, "Group description", fixed = TRUE)
    expect_match(html, "age &gt;= 18", fixed = TRUE)
  }
})


