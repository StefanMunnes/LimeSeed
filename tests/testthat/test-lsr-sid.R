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
