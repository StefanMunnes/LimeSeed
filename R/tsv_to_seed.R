# tsv_to_seed.R -- Import LimeSurvey TSV files as LimeSeed survey definitions

.tsv_value <- function(x) {
  x <- as.character(x %||% "")
  x[is.na(x)] <- ""
  x
}

.tsv_is_empty <- function(x) !nzchar(.tsv_value(x))

.tsv_same_value <- function(value, default) {
  !is.null(default) && identical(as.character(value), as.character(default))
}

.tsv_localized <- function(rows, column, languages) {
  values <- stats::setNames(vector("list", length(languages)), languages)
  for (lang in languages) {
    lang_rows <- rows[rows$language == lang, , drop = FALSE]
    values[[lang]] <- if (nrow(lang_rows) > 0L) {
      .tsv_value(lang_rows[[column]][[1L]])
    } else {
      ""
    }
  }
  if (length(languages) == 1L) {
    return(values[[1L]])
  }
  values
}

.tsv_has_text <- function(x) {
  length(x) > 0L && any(nzchar(as.character(unlist(x, use.names = FALSE))))
}

.tsv_unique_key <- function(code, used, fallback, scale = "") {
  key <- trimws(.tsv_value(code))
  if (!nzchar(key)) {
    key <- fallback
  }
  if (!key %in% used) {
    return(key)
  }

  suffix <- if (nzchar(scale)) paste0("_scale", scale) else "_2"
  candidate <- paste0(key, suffix)
  i <- 2L
  while (candidate %in% used) {
    i <- i + 1L
    candidate <- paste0(key, suffix, "_", i)
  }
  candidate
}

.read_limesurvey_tsv <- function(tsv) {
  if (!is.character(tsv) || length(tsv) != 1L || is.na(tsv) || !nzchar(tsv)) {
    stop(
      "tsv must be a non-empty path to a LimeSurvey TSV file.",
      call. = FALSE
    )
  }
  if (!file.exists(tsv)) {
    stop("TSV file does not exist: ", tsv, call. = FALSE)
  }

  df <- tryCatch(
    utils::read.delim(
      tsv,
      header = TRUE,
      quote = "\"",
      comment.char = "",
      check.names = FALSE,
      colClasses = "character",
      na.strings = NULL,
      fileEncoding = "UTF-8"
    ),
    error = function(e) {
      stop(
        "Could not read LimeSurvey TSV file: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

  names(df)[[1L]] <- sub("^\ufeff", "", names(df)[[1L]])
  names(df)[names(df) == "type/scale"] <- "type.scale"
  required <- c("id", "class", "type.scale", "name", "text", "language")
  missing <- setdiff(required, names(df))
  if (length(missing) > 0L) {
    stop(
      "TSV file is missing required column(s): ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  for (column in LS_COLUMNS) {
    if (!column %in% names(df)) df[[column]] <- ""
  }
  df[] <- lapply(df, .tsv_value)
  df$.row <- seq_len(nrow(df))
  df$.parent_question <- ""
  df$.parent_group <- ""

  structural <- df$class %in% c("G", "Q", "SQ", "A", "QTAM")
  for (lang in unique(df$language[structural])) {
    indices <- which(structural & df$language == lang)
    current_group <- ""
    current_question <- ""
    for (i in indices) {
      if (df$class[[i]] == "G") {
        current_group <- df$id[[i]]
        current_question <- ""
      } else if (df$class[[i]] == "Q") {
        current_question <- df$id[[i]]
        df$.parent_group[[i]] <- current_group
      } else {
        df$.parent_group[[i]] <- current_group
        df$.parent_question[[i]] <- current_question
      }
    }
  }

  # Quota-member rows are language-independent but occur immediately after
  # the question they reference, so associate them in the global row order.
  current_question <- ""
  for (i in seq_len(nrow(df))) {
    if (df$class[[i]] == "G") {
      current_question <- ""
    } else if (df$class[[i]] == "Q") {
      current_question <- df$id[[i]]
    } else if (df$class[[i]] == "QTAM") {
      df$.parent_question[[i]] <- current_question
    }
  }
  df
}

.tsv_primary_language <- function(df) {
  candidates <- df$text[df$class == "S" & df$name == "language"]
  candidates <- candidates[nzchar(candidates)]
  if (length(candidates) > 0L) {
    return(candidates[[1L]])
  }

  candidates <- df$text[
    df$class == "SL" & df$name == "surveyls_language"
  ]
  candidates <- candidates[nzchar(candidates)]
  if (length(candidates) > 0L) {
    return(candidates[[1L]])
  }

  candidates <- df$language[df$class %in% c("SL", "G", "Q")]
  candidates <- candidates[nzchar(candidates)]
  if (length(candidates) == 0L) {
    stop(
      "Could not determine the survey language from the TSV file.",
      call. = FALSE
    )
  }
  candidates[[1L]]
}

.tsv_languages <- function(df, primary_language) {
  additional <- df$text[df$class == "S" & df$name == "additional_languages"]
  additional <- if (length(additional) > 0L) additional[[1L]] else ""
  additional <- trimws(strsplit(additional, "\\s+")[[1L]])
  row_languages <- df$language[df$class %in% c("SL", "G", "Q", "SQ", "A")]
  unique(c(
    primary_language,
    additional[nzchar(additional)],
    row_languages[nzchar(row_languages)]
  ))
}

.tsv_import_settings <- function(df, primary_language, languages) {
  reverse_sl <- stats::setNames(
    names(LS_SL_SETTINGS),
    vapply(
      LS_SL_SETTINGS,
      function(spec) spec[["sl_name"]],
      character(1L)
    )
  )
  settings <- list()

  title_rows <- df[
    df$class == "SL" & df$name == "surveyls_title",
    ,
    drop = FALSE
  ]
  titles <- .tsv_localized(title_rows, "text", languages)
  if (!.tsv_has_text(titles)) {
    warning(
      "TSV contains no survey title; using 'Imported survey'.",
      call. = FALSE
    )
    if (length(languages) == 1L) {
      titles <- "Imported survey"
    } else {
      titles[[primary_language]] <- "Imported survey"
    }
  }
  settings$titles <- titles
  settings$language <- primary_language
  if (length(languages) > 1L) {
    settings$additional_languages <- paste(languages[-1L], collapse = " ")
  }

  s_rows <- df[df$class == "S", , drop = FALSE]
  for (field in names(LS_SETTINGS)) {
    rows <- s_rows[s_rows$name == field, , drop = FALSE]
    if (nrow(rows) == 0L) {
      next
    }
    value <- rows$text[[1L]]
    if (
      field %in%
        c("language", "additional_languages") ||
        .tsv_is_empty(value) ||
        .tsv_same_value(value, LS_SETTINGS[[field]]$default)
    ) {
      next
    }
    settings[[field]] <- value
  }

  sl_rows <- df[df$class == "SL", , drop = FALSE]
  for (sl_name in names(reverse_sl)) {
    field <- reverse_sl[[sl_name]]
    if (field == "titles") {
      next
    }
    spec <- LS_SL_SETTINGS[[field]]
    rows <- sl_rows[sl_rows$name == sl_name, , drop = FALSE]
    if (nrow(rows) == 0L) {
      next
    }

    if (isTRUE(spec$language)) {
      value <- .tsv_localized(rows, "text", languages)
      if (.tsv_has_text(value)) settings[[field]] <- value
    } else {
      primary_rows <- rows[rows$language == primary_language, , drop = FALSE]
      value <- if (nrow(primary_rows) > 0L) {
        primary_rows$text[[1L]]
      } else {
        rows$text[[1L]]
      }
      if (!.tsv_is_empty(value) && !.tsv_same_value(value, spec$default)) {
        settings[[field]] <- value
      }
    }
  }
  settings
}

.tsv_matching_rows <- function(df, class, id) {
  df[df$class == class & df$id == id, , drop = FALSE]
}

.tsv_import_question <- function(df, q_row, languages) {
  q_id <- q_row$id[[1L]]
  q_rows <- .tsv_matching_rows(df, "Q", q_id)
  if (nrow(q_rows) == 0L) {
    q_rows <- q_row
  }
  ls_type <- q_row$type.scale[[1L]]
  type_spec <- LS_TYPES[[ls_type]]
  question <- list(
    type = if (!is.null(type_spec) && length(type_spec$labels) > 0L) {
      type_spec$labels[[1L]]
    } else {
      ls_type
    },
    questionTexts = .tsv_localized(q_rows, "text", languages)
  )

  language_fields <- c(
    help = "helpTexts",
    default = "default",
    prefix = "prefix",
    suffix = "suffix"
  )
  for (column in names(language_fields)) {
    value <- .tsv_localized(q_rows, column, languages)
    if (.tsv_has_text(value)) question[[language_fields[[column]]]] <- value
  }

  core_fields <- c(
    relevance = "1",
    validation = "",
    mandatory = "N",
    other = "N",
    same_default = "0"
  )
  for (field in names(core_fields)) {
    value <- q_row[[field]][[1L]]
    if (nzchar(value) && value != core_fields[[field]]) {
      question[[field]] <- value
    }
  }

  if (!is.null(type_spec)) {
    for (option in setdiff(
      names(type_spec$options),
      c(Q_CORE_FIELDS, "text")
    )) {
      if (!option %in% names(q_rows)) {
        next
      }
      spec <- type_spec$options[[option]]
      if (isTRUE(spec$language)) {
        value <- .tsv_localized(q_rows, option, languages)
        if (.tsv_has_text(value)) question[[option]] <- value
      } else {
        value <- q_row[[option]][[1L]]
        if (nzchar(value) && !.tsv_same_value(value, spec$default)) {
          question[[option]] <- value
        }
      }
    }
  }

  sq_rows <- df[
    df$class == "SQ" &
      df$.parent_question == q_id &
      df$language == q_row$language[[1L]],
    ,
    drop = FALSE
  ]
  if (nrow(sq_rows) > 0L) {
    subquestions <- list()
    for (i in seq_len(nrow(sq_rows))) {
      sq <- sq_rows[i, , drop = FALSE]
      sq_name <- sq$name[[1L]]
      axis_scale <- sq$type.scale[[1L]]
      if (ls_type %in% c(";", ":") && axis_scale %in% c("", "0", "1")) {
        sq_name <- paste0(
          if (nzchar(sq_name)) sq_name else paste0("subquestion_", i),
          if (axis_scale == "1") "_x" else "_y"
        )
      }
      key <- .tsv_unique_key(
        sq_name,
        names(subquestions),
        paste0("subquestion_", i),
        sq$type.scale[[1L]]
      )
      if (ls_type %in% c(";", ":") && key != sq_name) {
        warning(
          "Question '", q_row$name[[1L]], "' has repeated subquestion key '",
          sq_name, "'; imported as '", key,
          "'. Review its axis and code before exporting.", call. = FALSE
        )
      }
      translated <- .tsv_matching_rows(df, "SQ", sq$id[[1L]])
      if (nrow(translated) == 0L) {
        translated <- sq
      }
      texts <- .tsv_localized(translated, "text", languages)
      attrs <- list()
      if (nzchar(sq$type.scale[[1L]]) && sq$type.scale[[1L]] != "0" &&
          !(ls_type %in% c(";", ":") && sq$type.scale[[1L]] == "1")) {
        attrs$type.scale <- sq$type.scale[[1L]]
      }
      if (nzchar(sq$relevance[[1L]]) && sq$relevance[[1L]] != "1") {
        attrs$relevance <- sq$relevance[[1L]]
      }
      if (nzchar(sq$mandatory[[1L]])) {
        attrs$mandatory <- sq$mandatory[[1L]]
      }
      if (nzchar(sq$same_default[[1L]]) && sq$same_default[[1L]] != "0") {
        attrs$same_default <- sq$same_default[[1L]]
      }
      help <- .tsv_localized(translated, "help", languages)
      default <- .tsv_localized(translated, "default", languages)
      if (.tsv_has_text(help)) {
        attrs$helpTexts <- help
      }
      if (.tsv_has_text(default)) {
        attrs$default <- default
      }
      subquestions[[key]] <- if (length(attrs) == 0L) {
        texts
      } else {
        c(list(subquestionTexts = texts), attrs)
      }
    }
    question$subquestions <- subquestions
  }

  answer_rows <- df[
    df$class == "A" &
      df$.parent_question == q_id &
      df$language == q_row$language[[1L]],
    ,
    drop = FALSE
  ]
  if (nrow(answer_rows) > 0L) {
    answer_options <- list()
    for (i in seq_len(nrow(answer_rows))) {
      answer <- answer_rows[i, , drop = FALSE]
      answer_code <- answer$name[[1L]]
      scale <- answer$type.scale[[1L]]
      dual_scale <- ls_type == "1" && answer$class[[1L]] == "A" &&
        scale %in% c("0", "1") && nzchar(trimws(answer_code))
      proposed_key <- if (dual_scale) {
        paste0(trimws(answer_code), "_", scale)
      } else {
        answer_code
      }
      key <- .tsv_unique_key(
        proposed_key,
        names(answer_options),
        paste0("answer_", i),
        scale
      )
      if (nzchar(proposed_key) && key != proposed_key) {
        warning(
          "Question '", q_row$name[[1L]], "' has repeated answer code '",
          proposed_key, "'; imported as '", key,
          "'. References and exported answer codes may change.",
          call. = FALSE
        )
      }
      translated <- if (answer$class[[1L]] == "SQ") {
        .tsv_matching_rows(df, "SQ", answer$id[[1L]])
      } else {
        df[
          df$class == "A" &
            df$.parent_question == q_id &
            df$name == answer$name[[1L]] &
            df$type.scale == answer$type.scale[[1L]],
          ,
          drop = FALSE
        ]
      }
      texts <- .tsv_localized(translated, "text", languages)
      attrs <- list()
      if (
        answer$class[[1L]] == "A" &&
          !(ls_type == "1" && dual_scale) &&
          nzchar(answer$type.scale[[1L]]) &&
          answer$type.scale[[1L]] != "0"
      ) {
        attrs$type.scale <- answer$type.scale[[1L]]
      }
      if (
        nzchar(answer$relevance[[1L]]) &&
          !(answer$class[[1L]] == "SQ" && answer$relevance[[1L]] == "1")
      ) {
        attrs$relevance <- answer$relevance[[1L]]
      }
      answer_options[[key]] <- if (length(attrs) == 0L) {
        texts
      } else {
        c(list(optionTexts = texts), attrs)
      }
    }
    question$answerOptions <- answer_options
  }
  question
}

.tsv_import_structure <- function(df, primary_language, languages) {
  primary <- df[
    df$language == primary_language & df$class %in% c("G", "Q"),
    ,
    drop = FALSE
  ]
  if (!any(primary$class == "G")) {
    stop("TSV file contains no question groups.", call. = FALSE)
  }

  structure <- list()
  current_group <- NULL
  group_number <- 0L
  question_number <- 0L
  for (i in seq_len(nrow(primary))) {
    row <- primary[i, , drop = FALSE]
    if (row$class[[1L]] == "G") {
      group_number <- group_number + 1L
      group_key <- .tsv_unique_key(
        row$name[[1L]],
        names(structure),
        paste0("group_", group_number)
      )
      if (
        !nzchar(trimws(row$name[[1L]])) ||
          group_key != trimws(row$name[[1L]])
      ) {
        warning(
          "Group name '", row$name[[1L]], "' is empty or duplicated; using key '",
          group_key, "'.",
          call. = FALSE
        )
      }
      group_rows <- .tsv_matching_rows(df, "G", row$id[[1L]])
      group_options <- list(
        titles = .tsv_localized(group_rows, "name", languages)
      )
      descriptions <- .tsv_localized(group_rows, "text", languages)
      if (.tsv_has_text(descriptions)) {
        group_options$descriptions <- descriptions
      }
      if (nzchar(row$relevance[[1L]]) && row$relevance[[1L]] != "1") {
        group_options$relevance <- row$relevance[[1L]]
      }
      if (nzchar(row$random_group[[1L]])) {
        group_options$random_group <- row$random_group[[1L]]
      }
      structure[[group_key]] <- list(groupOptions = group_options)
      current_group <- group_key
      next
    }

    if (is.null(current_group)) {
      next
    }
    question_number <- question_number + 1L
    q_code <- .tsv_unique_key(
      row$name[[1L]],
      unlist(lapply(structure, names), use.names = FALSE),
      paste0("question_", question_number)
    )
    if (nzchar(row$name[[1L]]) && q_code != row$name[[1L]]) {
      warning(
        "Repeated question code '", row$name[[1L]], "' imported as '",
        q_code, "'; expressions and quota references are not rewritten.",
        call. = FALSE
      )
    }
    structure[[current_group]][[q_code]] <- .tsv_import_question(
      df,
      row,
      languages
    )
  }
  structure
}

.tsv_import_quota <- function(df, languages) {
  qta <- df[df$class == "QTA", , drop = FALSE]
  if (nrow(qta) == 0L) {
    return(NULL)
  }

  quotas <- list()
  for (i in seq_len(nrow(qta))) {
    row <- qta[i, , drop = FALSE]
    key <- .tsv_unique_key(row$name[[1L]], names(quotas), paste0("quota_", i))
    quota <- list(
      limit = suppressWarnings(as.integer(row$mandatory[[1L]])),
      members = list()
    )
    if (is.na(quota$limit)) {
      quota$limit <- 0L
    }
    if (nzchar(row$other[[1L]]) && row$other[[1L]] != "1") {
      quota$action <- suppressWarnings(as.integer(row$other[[1L]]))
    }
    if (nzchar(row$default[[1L]]) && row$default[[1L]] != "1") {
      quota$active <- suppressWarnings(as.integer(row$default[[1L]]))
    }
    if (nzchar(row$same_default[[1L]]) && row$same_default[[1L]] != "0") {
      quota$autoloadURL <- suppressWarnings(as.integer(row$same_default[[1L]]))
    }

    members <- df[
      df$class == "QTAM" & df$related_id == row$id[[1L]],
      ,
      drop = FALSE
    ]
    if (nrow(members) > 0L) {
      for (j in seq_len(nrow(members))) {
        q_rows <- df[
          df$class == "Q" & df$id == members$.parent_question[[j]],
          ,
          drop = FALSE
        ]
        if (nrow(q_rows) == 0L) {
          next
        }
        q_code <- q_rows$name[[1L]]
        quota$members[[q_code]] <- c(
          quota$members[[q_code]],
          members$name[[j]]
        )
      }
    }

    texts <- df[
      df$class == "QTALS" & df$related_id == row$id[[1L]],
      ,
      drop = FALSE
    ]
    if (nrow(texts) > 0L) {
      message_texts <- .tsv_localized(texts, "relevance", languages)
      urls <- .tsv_localized(texts, "text", languages)
      descriptions <- .tsv_localized(texts, "help", languages)
      if (.tsv_has_text(message_texts)) {
        quota$messageTexts <- message_texts
      }
      if (.tsv_has_text(urls)) {
        quota$urls <- urls
      }
      if (.tsv_has_text(descriptions)) quota$urlDescriptions <- descriptions
    }
    quotas[[key]] <- quota
  }
  quotas
}

.tsv_assert_yaml_file <- function(path, component) {
  if (
    !is.character(path) ||
      length(path) != 1L ||
      is.na(path) ||
      !nzchar(path)
  ) {
    stop(
      "seed path for '",
      component,
      "' must be a non-empty string.",
      call. = FALSE
    )
  }
  if (dir.exists(path)) {
    stop(
      "seed path for '",
      component,
      "' points to a directory: ",
      path,
      call. = FALSE
    )
  }
  if (!tolower(tools::file_ext(path)) %in% c("yml", "yaml")) {
    stop(
      "seed path for '",
      component,
      "' must end in .yml or .yaml.",
      call. = FALSE
    )
  }
  invisible(path)
}

.tsv_report_written <- function(path) {
  message("Written: ", normalizePath(path, winslash = "/", mustWork = TRUE))
}

.tsv_write_seed <- function(imported, seed) {
  if (!is.character(seed) || length(seed) < 1L || length(seed) > 3L) {
    stop(
      "seed must be one output path or a named character vector of up to ",
      "three component paths.",
      call. = FALSE
    )
  }

  seed_names <- names(seed)
  has_names <- !is.null(seed_names) && any(nzchar(seed_names))
  if (has_names) {
    if (any(!nzchar(seed_names)) || anyDuplicated(seed_names)) {
      stop(
        "Every element of a named seed vector must have a unique name.",
        call. = FALSE
      )
    }
    unknown <- setdiff(seed_names, c("settings", "structure", "quota"))
    if (length(unknown) > 0L) {
      stop(
        "Named seed entries must be 'settings', 'structure', or 'quota'.",
        call. = FALSE
      )
    }

    for (component in seed_names) {
      .tsv_assert_yaml_file(unname(seed[[component]]), component)
    }
    paths <- normalizePath(unname(seed), mustWork = FALSE)
    if (anyDuplicated(paths)) {
      stop("Named seed entries must use distinct output paths.", call. = FALSE)
    }

    for (component in seed_names) {
      path <- unname(seed[[component]])
      if (component == "quota" && is.null(imported$quota)) {
        warning(
          "TSV contains no quota definitions; quota file was not written.",
          call. = FALSE
        )
        next
      }
      .lst_write_yaml(
        imported[[component]],
        path,
        component,
        add_valid = FALSE
      )
      .tsv_report_written(path)
    }
    return(invisible(imported))
  }

  if (length(seed) != 1L || !is.null(seed_names)) {
    stop(
      "An unnamed seed must be one YAML filename or one folder path.",
      call. = FALSE
    )
  }
  target <- unname(seed[[1L]])
  if (is.na(target) || !nzchar(target)) {
    stop("seed must be a non-empty output path.", call. = FALSE)
  }

  is_folder <- dir.exists(target) ||
    grepl("[/\\\\]$", target) ||
    !nzchar(tools::file_ext(target))
  if (is_folder) {
    if (file.exists(target) && !dir.exists(target)) {
      stop("seed folder path is an existing file: ", target, call. = FALSE)
    }
    if (!dir.exists(target) && !dir.create(target, recursive = TRUE)) {
      stop("Could not create seed output folder: ", target, call. = FALSE)
    }
    quota_files <- list.files(target, pattern = "^quota\\.ya?ml$", ignore.case = TRUE)
    if (is.null(imported$quota) && length(quota_files) > 0L) {
      stop(
        "seed folder contains an existing quota file but the TSV has no quotas; ",
        "remove or relocate the quota file before writing.",
        call. = FALSE
      )
    }
    .lst_write_yaml(imported, target, "survey", add_valid = FALSE)
    components <- c("settings", "structure", if (!is.null(imported$quota)) "quota")
    for (component in components) {
      .tsv_report_written(file.path(target, paste0(component, ".yml")))
    }
    return(invisible(imported))
  }

  .tsv_assert_yaml_file(target, "survey")
  .lst_write_yaml(imported, target, "survey", add_valid = FALSE)
  .tsv_report_written(target)
  invisible(imported)
}

#' Import a LimeSurvey TSV file as a LimeSeed YAML survey
#'
#' Reconstructs a LimeSeed survey definition from a tab-separated survey
#' structure exported by LimeSurvey. Survey settings, translated texts,
#' question attributes, subquestions, answer options, and quotas are imported.
#' For single-language surveys, translated fields are returned as plain scalar
#' values; named language lists are retained only for multilingual surveys.
#' Group keys use the primary-language names in the TSV; missing or duplicated
#' names receive unique fallback keys. Translated displayed names are retained
#' in groupOptions$titles. Dual-scale answer keys use `_0` or `_1`; text and
#' numeric array subquestion keys use `_x` for scale 1 and `_y` for scale 0.
#' The exporter removes these suffixes and restores the TSV scale columns.
#' Import is not guaranteed to be lossless: unsupported settings, columns,
#' classes and assessment values are not represented. Validate and review the
#' result before using it in LimeSurvey.
#'
#' @param tsv Path to a LimeSurvey .tsv survey structure export.
#' @param seed Optional output destination. Leave as NULL to return the imported
#'   seed as an R list. Supply one YAML filename to write a combined seed with
#'   nested settings, structure, and optional quota sections; supply a folder
#'   path to write settings.yml, structure.yml, and, when present, quota.yml; or
#'   supply a named character vector with up to three paths named settings,
#'   structure, and quota to choose separate component files. Written files
#'   are reported with their absolute paths.
#'
#' @return The imported list with settings, structure, and, when present, quota.
#'   It is returned visibly when seed is NULL and invisibly after writing YAML.
#'
#' @seealso [seed_to_tsv()], [load_seed()], [validate_seed()]
#'
#' @examples
#' \dontrun{
#' imported <- tsv_to_seed("limesurvey_survey_123456.tsv")
#' tsv_to_seed("limesurvey_survey_123456.tsv", "survey.yaml")
#' tsv_to_seed("limesurvey_survey_123456.tsv", "survey-yaml")
#' tsv_to_seed(
#'   "limesurvey_survey_123456.tsv",
#'   c(
#'     settings = "yaml/settings.yml",
#'     structure = "yaml/structure.yml",
#'     quota = "yaml/quota.yml"
#'   )
#' )
#' }
#'
#' @export
tsv_to_seed <- function(tsv, seed = NULL) {
  df <- .read_limesurvey_tsv(tsv)
  primary_language <- .tsv_primary_language(df)
  languages <- .tsv_languages(df, primary_language)
  imported <- list(
    settings = .tsv_import_settings(df, primary_language, languages),
    structure = .tsv_import_structure(df, primary_language, languages)
  )
  quota <- .tsv_import_quota(df, languages)
  if (!is.null(quota)) {
    imported$quota <- quota
  }

  message(
    "Imported: ",
    length(imported$structure),
    " group(s) | ",
    sum(vapply(
      imported$structure,
      function(group) {
        length(setdiff(names(group), "groupOptions"))
      },
      integer(1L)
    )),
    " question(s) | ",
    length(languages),
    " language(s)"
  )

  if (is.null(seed)) {
    return(imported)
  }
  .tsv_write_seed(imported, seed)
}
