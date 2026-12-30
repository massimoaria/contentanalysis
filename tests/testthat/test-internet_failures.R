test_that("get_example_paper fails gracefully when the download fails", {
  skip_if_not_installed("mockery")

  for (signal in list(stop, warning)) {
    mockery::stub(get_example_paper, "system.file", "")
    mockery::stub(
      get_example_paper, "download.file",
      function(...) signal("cannot open URL")
    )

    expect_no_warning(
      expect_message(path <- get_example_paper(), "Could not download")
    )
    expect_null(path)
  }
})

test_that("get_example_paper still rejects unknown examples", {
  expect_error(suppressMessages(get_example_paper("missing.pdf")), "not found")
})

test_that("gemini_content_ai fails gracefully without an Internet connection", {
  local_mocked_bindings(
    req_perform = function(...) stop("Could not resolve host"),
    .package = "contentanalysis"
  )

  result <- gemini_content_ai(prompt = "test", api_key = "fake")
  expect_match(result, "^ERROR: Request failed")
})
