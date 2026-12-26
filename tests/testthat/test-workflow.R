test_that("the update workflow installs the SQLite deps and publishes to the current release", {
  candidates <- c(
    file.path(getwd(), ".github", "workflows", "update.yml"),
    file.path(getwd(), "..", "..", ".github", "workflows", "update.yml")
  )
  path <- candidates[file.exists(candidates)][1]
  yml <- readLines(path)
  # The pipeline is dependency-light: it uses git + gh + base R, never ctv,
  # knitr, rmarkdown, or a pandoc toolchain.
  expect_false(any(grepl("ctv|knitr|rmarkdown|pandoc", yml)))
  expect_true(any(grepl("any::RSQLite", yml)))
  expect_true(any(grepl("gh release upload current", yml)))
  expect_true(any(grepl("Rscript scripts/update.R", yml)))
  # The integrity manifest is attached to the release alongside the DB.
  expect_true(any(grepl("out/manifest.json", yml)))
})

test_that("a missing description fails a pull request and not the daily run", {
  suite <- "        run: Rscript tests/testthat.R"
  workflow <- function(name) {
    readLines(testthat::test_path("..", "..", ".github", "workflows", name))
  }
  wf <- workflow("update.yml")
  at <- which(wf == suite)
  expect_length(at, 1L)
  expect_match(wf[at - 1L], '^          SKIP_DICTIONARY_TEST: "true"$')
  test_yml <- workflow("test.yml")
  expect_true(suite %in% test_yml)
  expect_true("  pull_request:" %in% test_yml)
  expect_false(any(grepl("SKIP_DICTIONARY_TEST:", test_yml, fixed = TRUE)))
})
