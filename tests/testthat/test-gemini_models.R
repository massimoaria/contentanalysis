# Fake Gemini API: only the models in `working` answer to generateContent
local_fake_gemini <- function(listed, working = listed, env = parent.frame()) {
  requested <- character()
  local_mocked_bindings(
    req_perform = function(req, ...) {
      if (!grepl(":generateContent", req$url, fixed = TRUE)) {
        if (is.null(listed)) stop("HTTP 500 Internal Server Error.")
        return(httr2::response_json(body = list(
          models = lapply(listed, function(m) {
            list(
              name = paste0("models/gemini-", m),
              supportedGenerationMethods = list("generateContent")
            )
          })
        )))
      }
      model <- sub(".*/gemini-(.*):generateContent.*", "\\1", req$url)
      requested <<- c(requested, model)
      if (!model %in% working) stop("HTTP 404 Not Found.")
      httr2::response_json(body = list(
        candidates = list(list(content = list(parts = list(list(text = model)))))
      ))
    },
    .package = "contentanalysis",
    .env = env
  )
  function() requested
}

ask <- function(...) {
  unname(gemini_content_ai(prompt = "test", api_key = "fake", ...))
}

test_that("the default model is Google's alias for the current one", {
  local_fake_gemini("flash-latest")
  expect_no_message(result <- ask())
  expect_equal(result, "flash-latest")
})

test_that("model names work with or without prefix", {
  local_fake_gemini("3.8-flash")
  expect_equal(ask(model = "3.8-flash"), "3.8-flash")
  expect_equal(ask(model = "gemini-3.8-flash"), "3.8-flash")
})

test_that("a retired model is replaced within its family", {
  local_fake_gemini(c("flash-latest", "flash-lite-latest", "pro-latest"))
  expect_message(result <- ask(model = "2.5-flash"), "Using 'flash-latest'")
  expect_equal(result, "flash-latest")
  expect_equal(suppressMessages(ask(model = "2.5-flash-lite")), "flash-lite-latest")
  expect_equal(suppressMessages(ask(model = "2.5-pro")), "pro-latest")
  # also without retries for overloaded servers
  expect_equal(suppressMessages(ask(model = "2.5-flash", retry_503 = 1)), "flash-latest")
})

test_that("the newest stable Flash model is used if the aliases are gone", {
  local_fake_gemini(c("3.9-flash", "3.10-flash", "3.11-flash-image", "omni-1.2-flash"))
  expect_equal(suppressMessages(ask()), "3.10-flash")
})

test_that("each model is tried once and the failure is informative", {
  requested <- local_fake_gemini(c("flash-latest", "3.8-flash"), working = character())
  result <- suppressMessages(ask(model = "2.5-flash"))
  expect_match(result, "^ERROR: HTTP 404: Gemini model")
  expect_equal(requested(), c("2.5-flash", "flash-latest", "3.8-flash"))
})

test_that("a failure in listing the models is handled", {
  local_fake_gemini(NULL)
  expect_match(ask(), "^ERROR: HTTP 404: Gemini model 'flash-latest'")
})
