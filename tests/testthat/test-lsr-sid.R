test_that("lsr_write_sid replaces an existing sid and preserves comments", {
  f <- tempfile(fileext = ".yaml")
  writeLines(
    c(
      "settings:",
      "  language: en",
      "  sid: 123 # old",
      "structure:",
      "  G1: {}"
    ),
    f
  )
  lsr_write_sid(f, sid = 456)
  expect_equal(yaml::read_yaml(f)$settings$sid, 456L)
  expect_true(any(grepl("^  sid: 456 # old$", readLines(f))))
})

test_that("lsr_write_sid inserts sid when missing", {
  f <- tempfile(fileext = ".yml")
  writeLines(c("language: en", "titles: Survey"), f)
  lsr_write_sid(f, sid = 42)
  expect_equal(tail(readLines(f), 1), "sid: 42")
})

test_that("sid write-back preserves line endings and existing blank lines", {
  f <- tempfile(fileext = ".yaml")
  on.exit(unlink(f), add = TRUE)

  for (sep in c("\n", "\r\n")) {
    for (final_newline in c(FALSE, TRUE)) {
      suffix <- if (final_newline) sep else ""
      original <- paste0(
        paste(c("settings:", "  language: en", "", "structure:", "  G1: {}"),
          collapse = sep
        ),
        suffix
      )
      inserted <- paste0(
        paste(c("settings:", "  language: en", "  sid: 42", "", "structure:", "  G1: {}"),
          collapse = sep
        ),
        suffix
      )
      writeBin(charToRaw(original), f)

      # yaml::read_yaml warns when the source has no final newline.
      suppressWarnings(lsr_write_sid(f, sid = 42))
      expect_identical(readBin(f, "raw", n = file.size(f)), charToRaw(inserted))

      suppressWarnings(lsr_write_sid(f, sid = 456))
      replaced <- sub("sid: 42", "sid: 456", inserted, fixed = TRUE)
      expect_identical(readBin(f, "raw", n = file.size(f)), charToRaw(replaced))
    }
  }
})
