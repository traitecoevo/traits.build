# `test_expect_allowed_text()` checks only the elements that can hold a
# disallowed character. It must pass, fail and report exactly as checking every
# element did.
reference_allowed_text <- function(object, is_data = FALSE, is_col_names = FALSE, info, label) {
  if (length(object) > 0) {
    if (is_data) {
      disallowed <- object %>% lapply(check_disallowed_chars, exceptions = c("")) %>% simplify2array()
    } else {
      disallowed <- object %>% lapply(check_disallowed_chars) %>% simplify2array()
    }
    check <- disallowed %>% lapply(any) %>% unlist()
    txt <- "\n"
    for (i in which(check)) {
      if (is_col_names) {
        txt <- sprintf("%s\t- col %s: %s\n", txt, i, colour_characters(object[[i]], which(disallowed[[i]])))
      } else {
        txt <- sprintf("%s\t- ln %s: %s\n", txt, i, colour_characters(object[[i]], which(disallowed[[i]])))
      }
    }
    if (is_data) {
      testthat::expect(
        identical(as.vector(all(!check)), TRUE),
        sprintf("%s\tdisallowed characters in data detected: %s\n\tPlease replace using `custom_R_code`", info, txt)
      )
    } else {
      testthat::expect(
        identical(as.vector(all(!check)), TRUE),
        sprintf("%s - disallowed characters in %s detected: \n%s", info, label, txt)
      )
    }
  }
  invisible(object)
}

outcome <- function(f, ...) {
  e <- tryCatch(testthat::capture_expectation(f(...)), error = function(e) e)
  if (is.null(e)) return("no expectation")
  c(class(e)[1], conditionMessage(e))
}

same_as_reference <- function(x) {
  for (is_data in c(FALSE, TRUE)) {
    for (is_col_names in c(FALSE, TRUE)) {
      expect_identical(
        outcome(test_expect_allowed_text, x, is_data = is_data, is_col_names = is_col_names, info = "i", label = "l"),
        outcome(reference_allowed_text, x, is_data = is_data, is_col_names = is_col_names, info = "i", label = "l"),
        info = paste(deparse(x), collapse = "")
      )
    }
  }
}

test_that("the result and message are those of checking every element", {
  invalid <- rawToChar(as.raw(c(0x61, 0xe9, 0x62)))  # latin1 é: not valid UTF-8
  pool <- c("a", "ab", "plant height", "", NA, "1.5", "café", "Ósvaldsson", "ñ", "≤",
            "naïve x", "µm", "º", "del\177", invalid, "x y", "Brassica × napus")
  set.seed(2)
  for (k in 1:300) {
    same_as_reference(sample(pool, sample(1:8, 1), replace = TRUE))
  }
  same_as_reference(character(0))
  same_as_reference(c(NA_character_, NA_character_))
  # Every element the same number of characters, the case `simplify2array()` makes a matrix of
  same_as_reference(c("ab", "cd"))
  same_as_reference(c("aé", "cd"))
  same_as_reference(c("é", "c"))
  same_as_reference(c("ñ", "c"))
  same_as_reference(c(invalid, "abc"))
  same_as_reference(c("abc", "abc", invalid))
})

test_that("the count of pieces matches util_split_chars()", {
  invalid <- rawToChar(as.raw(c(0x61, 0xe9, 0x62)))
  x <- c("a", "", NA, "café", invalid, "≤≤", "del\177")
  n <- ifelse(is.na(x), 1L, ifelse(validUTF8(x), nchar(x, type = "chars", allowNA = TRUE), nchar(x, type = "bytes")))
  expect_identical(n, lengths(lapply(x, util_split_chars)))
})
