# Tests for align_small_caps(): small-caps fragments must share the same line (#5)

align <- function(...) contentanalysis:::align_small_caps(data.frame(...))

test_that("the remainder of a small-caps word gets the y of its initial", {
  words <- align(
    x = c(69, 100, 105, 123), y = c(75, 75, 77, 75),
    width = c(28, 5, 15, 23), height = c(8, 8, 5, 8),
    text = c("contrast", "S", "MITH", "(1981)")
  )
  expect_equal(words$y, rep(75, 4))

  # without alignment these fragments fall into different lines
  expect_match(
    contentanalysis:::reconstruct_text_structured(words, y_tolerance = 2),
    "contrast SMITH (1981)", fixed = TRUE
  )
})

test_that("other tokens are not moved", {
  unchanged <- function(text, x, y, width, height) {
    expect_equal(align(x, y, width, height, text = text)$y, y)
  }
  # real word space
  unchanged(c("A", "NEW"), c(50, 58), c(75, 77), c(5, 15), c(8, 5))
  # next line, same horizontal position
  unchanged(c("S", "MITH"), c(50, 55), c(75, 87), c(5, 15), c(8, 5))
  # superscript: different baseline
  unchanged(c("S", "AB"), c(50, 55), c(75, 74), c(5, 6), c(8, 5))
  # math subscripts: D_KL, R_ZX
  unchanged(c("D", "KL"), c(50, 55), c(75, 78), c(5, 9), c(10, 8))
  unchanged(c("R", "ZX"), c(50, 55), c(75, 78), c(5, 9), c(9, 7))
  # taller than the initial
  unchanged(c("S", "MITH"), c(50, 55), c(77, 75), c(5, 15), c(5, 8))
  # footnote marker after a word
  unchanged(c("permutation.", "3"), c(50, 100), c(75, 73), c(50, 3), c(8, 5))
})

test_that("pages without words or geometry are returned as they are", {
  empty <- data.frame(
    x = integer(), y = integer(), width = integer(), height = integer(),
    text = character()
  )
  expect_equal(contentanalysis:::align_small_caps(empty), empty)
  no_height <- data.frame(x = 1, y = 1, text = "S")
  expect_equal(contentanalysis:::align_small_caps(no_height), no_height)
})

test_that("a real space in the PDF keeps the words apart", {
  # from a typeset paper: "traditional R API.", with a narrow word space
  words <- data.frame(
    x = c(80, 111, 120), y = c(707, 708, 707), width = c(27, 7, 22),
    height = 10, space = TRUE, text = c("tional", "R", "API.")
  )
  expect_equal(contentanalysis:::align_small_caps(words), words)
  expect_equal(contentanalysis:::join_line_tokens(words), "tional R API.")
})

test_that("a space recorded inside a small-caps word is ignored", {
  # from a typeset paper: "CONTRIBUTED" in small caps, space = TRUE
  words <- data.frame(
    x = c(50, 58), y = c(75, 77), width = c(8, 60), height = c(12, 9),
    space = c(TRUE, TRUE), text = c("C", "ONTRIBUTED")
  )
  aligned <- contentanalysis:::align_small_caps(words)
  expect_equal(aligned$y, c(75, 75))
  expect_equal(contentanalysis:::join_line_tokens(aligned), "CONTRIBUTED")
})
