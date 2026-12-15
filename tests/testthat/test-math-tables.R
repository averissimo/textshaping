# Tests for load_math_font() in src/math_tables.cpp. It is a static C++ helper,
# so it is exercised through the internal wrappers that call it
# (has_math_table(), get_math_constants(), ...).
#
# Which loader runs depends on the HarfBuzz version textshaping was built
# against: hb_blob_create_from_file(_or_fail) on HarfBuzz >= 1.7.7, the
# FreeType face from systemfonts otherwise. Both must give the same results.

# Path and index of an installed font with a MATH table, or skip
math_font <- function() {
  fonts <- systemfonts::system_fonts()
  fonts <- fonts[grepl("math", fonts$family, ignore.case = TRUE), ]
  for (i in seq_len(nrow(fonts))) {
    idx <- as.integer(fonts$index[i])
    ok <- tryCatch(has_math_table(fonts$path[i], idx), error = function(e) FALSE)
    if (isTRUE(ok)) return(list(path = fonts$path[i], index = idx))
  }
  skip("No font with a MATH table installed")
}

# Named vector of MATH constants
math_constants <- function(font, size = 12, res = 72) {
  x <- get_math_constants(font$path, font$index, size, res)
  stats::setNames(x$value, x$name)
}

test_that("load_math_font() loads a font with a MATH table", {
  font <- math_font()
  expect_true(has_math_table(font$path, font$index))

  constants <- math_constants(font)
  expect_length(constants, 56)
  expect_true(all(is.finite(constants)))
  expect_gt(constants[["AxisHeight"]], 0)
  expect_gt(constants[["FractionRuleThickness"]], 0)
})

test_that("load_math_font() errors on a missing file", {
  missing <- tempfile(fileext = ".otf")
  expect_error(has_math_table(missing, 0L), "Failed to load font file")
  expect_error(get_math_constants(missing, 0L, 12, 72), "Failed to load font file")
})

test_that("load_math_font() does not report MATH data for non-font files", {
  # Depending on the loader these either error or load an empty face; both
  # are fine as long as no MATH table is reported
  garbage <- tempfile(fileext = ".otf")
  writeLines("this is not a font", garbage)
  empty <- tempfile(fileext = ".otf")
  file.create(empty)
  on.exit(unlink(c(garbage, empty)), add = TRUE)

  for (f in c(garbage, empty)) {
    res <- tryCatch(has_math_table(f, 0L), error = function(e) FALSE)
    expect_false(res)
  }
})

test_that("load_math_font() loads fonts without a MATH table", {
  path <- systemfonts::match_fonts("sans")$path
  skip_if_not(file.exists(path))
  skip_if(has_math_table(path, 0L), "Default sans font has a MATH table")

  expect_false(has_math_table(path, 0L))
  # The font loads, but the MATH-specific queries reject it
  expect_error(get_math_constants(path, 0L, 12, 72), "does not have MATH table")
})

test_that("load_math_font() scales the font by size and resolution", {
  font <- math_font()
  c12 <- math_constants(font, size = 12, res = 72)
  c24 <- math_constants(font, size = 24, res = 72)

  # Doubling the size doubles lengths (allowing for rounding)
  expect_equal(c24[["AxisHeight"]], 2 * c12[["AxisHeight"]], tolerance = 1)
  expect_equal(c24[["MathLeading"]], 2 * c12[["MathLeading"]], tolerance = 1)
  # Percentages are not scaled
  expect_identical(c24[["ScriptPercentScaleDown"]], c12[["ScriptPercentScaleDown"]])

  # Doubling the resolution is the same as doubling the size
  expect_identical(math_constants(font, size = 12, res = 144), c24)
  # A non-positive resolution falls back to 72 dpi
  expect_identical(math_constants(font, size = 12, res = 0), c12)
})

test_that("load_math_font() clamps invalid and extreme sizes", {
  font <- math_font()
  c12 <- math_constants(font, size = 12)

  # Non-finite or tiny sizes clamp to a scale of 1, so lengths round to ~0
  for (size in c(NaN, Inf, -Inf, -12, 0)) {
    constants <- math_constants(font, size = size)
    expect_true(all(is.finite(constants)), info = paste("size =", size))
    expect_lte(abs(constants[["AxisHeight"]]), 1)
  }

  # Huge sizes clamp to a scale of 1e7 instead of overflowing
  big <- math_constants(font, size = 1e9)
  expect_true(all(is.finite(big)))
  expect_equal(
    big[["AxisHeight"]] / c12[["AxisHeight"]],
    1e7 / (12 * 64),
    tolerance = 0.01
  )
})
