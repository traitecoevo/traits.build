
# Check that `object` runs without an error, reporting the error as a failure.
#
# The value is kept from the one evaluation. Returning `object` after an error
# forced the promise a second time, which raised the error again outside the
# check: each failure was reported twice, the second time with a backtrace and a
# "restarting interrupted promise evaluation" warning (#213).
#
# `stop_on_failure`: the later checks of a dataset use what this step makes
# (the data, the metadata, the parsed traits), so after a failure they would
# only report follow-on errors. Stop the dataset's checks instead.
# `warnings_fail`: report a warning as a failure, as `expect_silent()` did at the
# steps that used it, rather than letting it through.
test_expect_no_error <- function(object, info, stop_on_failure = TRUE,
                                 warnings_fail = FALSE) {

  warnings <- character()

  error <- tryCatch(
    withCallingHandlers({
      force(object)
      NULL
    }, warning = function(w) {
      if (warnings_fail) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    }),
    error = function(e) e
  )

  testthat::expect(
    is.null(error),
    if (is.null(error)) {
      ""
    } else {
      sprintf("%s threw an error:\n\n" %+% red("%s"), info, conditionMessage(error))
    }
  )

  if (warnings_fail) {
    testthat::expect(
      length(warnings) == 0,
      sprintf("%s gave a warning:\n\n" %+% red("%s"), info,
              paste(unique(warnings), collapse = "\n"))
    )
  }

  if (!is.null(error)) {
    if (stop_on_failure) test_stop_dataset()
    return(invisible(NULL))
  }

  invisible(object)
}


# End the checks of the dataset being tested, after a failure that the
# remaining checks depend on. Recorded as a skip, which `test_that()` reports
# without a backtrace, and the next dataset is checked as usual. The skips are
# listed together at the end of the run, so each names its dataset: the
# `dataset_id` of the loop in `dataset_test_worker()`, found up the call stack.
test_stop_dataset <- function() {
  dataset_id <- dynGet("dataset_id", ifnotfound = "this dataset")
  testthat::skip(sprintf(
    "%s: the remaining checks were not run. Fix the failure above, then run `dataset_test()` again",
    dataset_id
  ))
}


# Describe the rows `readr::read_csv()` could not parse, from `readr::problems()`,
# naming the line of each (readr counts the header as line 1). At most `n` are
# listed, so one broken quote that spoils the rest of a file stays readable.
util_format_read_problems <- function(problems, n = 10) {

  if (nrow(problems) == 0) {
    return("no problems reading the file")
  }

  shown <- utils::head(problems, n)
  lines <- sprintf(
    "line %s, column %s: expected %s, found %s",
    shown$row, shown$col, shown$expected, shown$actual
  )
  if (nrow(problems) > n) {
    lines <- c(lines, sprintf("... and %d more", nrow(problems) - n))
  }

  sprintf(
    "%d problem(s) reading the file:\n\t%s",
    nrow(problems), paste(lines, collapse = "\n\t")
  )
}


test_expect_no_warning <- function(object, info) {
  warning <- tryCatch({
    object
    NULL
  }, warning = function(w) {
    w
  })
  testthat::expect(is.null(warning), info)
}


test_expect_is_in <- function(object, expected, info, label, na.rm = TRUE) {

    if (na.rm)
      object <- object[!is.na(object)]
    i <- object %in% expected

    comp <- testthat::compare(all(i), TRUE)
    testthat::expect(
      comp$equal,
      sprintf(
        "%s - %s should not contain: '%s'",
        info, label,
        paste(object[!i], collapse = "', '")
      ))

    invisible(object)
  }


test_expect_contains <- function(object, expected, info) {

  i <- expected %in% object

  comp <- testthat::compare(all(i), TRUE)
  testthat::expect(
    comp$equal,
    sprintf("%s - does not contain: '%s'", info, paste(expected[!i], collapse = "', '"))
  )

  invisible(object)
}


test_expect_allowed <- function(object, allowed, info, label) {

  i <- object %in% allowed

  comp <- testthat::compare(all(i), TRUE)
  testthat::expect(
    comp$equal,
    sprintf(
      "%s - %s include(s) invalid terms: '%s'",
      info, label,
      paste(object[!i], collapse = "', '")
    ))

  invisible(object)
}


test_expect_equal <- function(object, expected, info) {
  i <- object == expected
  comp <- testthat::compare(all(i), TRUE)
  testthat::expect(comp$equal, info)
}


test_expect_true <- function(object, info) {
  i <- object == TRUE
  comp <- testthat::compare(all(i), TRUE)
  testthat::expect(comp$equal, info)
}


test_expect_false <- function(object, info) {
  i <- object == FALSE
  comp <- testthat::compare(all(i), TRUE)
  testthat::expect(comp$equal, info)
}


test_expect_named <- function(object, expected_names, info, label) {

  if (missing(expected_names)) {
    testthat::expect(
      !identical(names(object), NULL),
      sprintf("%s - %s do not exist", info, label))
  } else {
    testthat::expect(
      identical(names(object), expected_names),
      sprintf(
        "%s\tnames of %s (%s) don't match %s",
        info,
        label, paste0("'", names(object), "'", collapse = ", "),
        paste0("'", expected_names, "'", collapse = ", ")
      )
    )
  }
}


test_expect_type <- function(object, type, info, label) {
  stopifnot(is.character(type), length(type) == 1)
  testthat::expect(
    identical(typeof(object), type),
    sprintf("%s - %s has type %s, not %s", info, label, typeof(object), type)
  )
}


test_expect_not_NA <- function(object, info, label) {
  i <- !is.na(object)
  comp <- testthat::compare(all(i), TRUE)
  testthat::expect(comp$equal, sprintf("%s - %s contain(s) NAs", info, label))
  invisible(object)
}


test_expect_length_zero <- function(object, info, label) {
  comp <- testthat::compare(length(object), 0)
  testthat::expect(comp$equal, sprintf("%s: %s", info, label))
  invisible(object)
}


test_expect_unique <- function(object, info, label) {
  x <- table(unlist(object))
  i <- x == 1
  comp <- testthat::compare(all(i), TRUE)
  testthat::expect(comp$equal, sprintf("%s - %s not unique: '%s'", info, label, paste(names(x)[!i], collapse = "', '")))
  invisible(object)
}


test_expect_allowed_text <- function(object, is_data = FALSE, is_col_names = FALSE, info, label) {

  if (length(object) > 0) {

    if (is_data) {
      disallowed <- util_disallowed_chars_by_element(object, exceptions = c(""))
    } else {
      disallowed <- util_disallowed_chars_by_element(object, exceptions = util_allowed_characters())
    }

    check <- disallowed %>% lapply(any) %>% unlist()

    txt <- "\n"
    for (i in which(check)) {
      if (is_col_names) {
        txt <- sprintf(
          "%s\t- col %s: %s\n",
          txt, i, colour_characters(object[[i]], which(disallowed[[i]])))
      } else {
        txt <- sprintf(
          "%s\t- ln %s: %s\n",
          txt, i, colour_characters(object[[i]], which(disallowed[[i]])))
      }

    }

    if (is_data) {
      testthat::expect(
        identical(as.vector(all(!check)), TRUE),
        sprintf(
          "%s\tdisallowed characters in data detected: %s\n\tPlease replace using `custom_R_code`",
          info, txt
        )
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


#' Check each element of a vector for disallowed characters
#'
#' Returns what `lapply(object, check_disallowed_chars, exceptions = exceptions)
#' %>% simplify2array()` returns, wherever `test_expect_allowed_text()` reads
#' it. Only a character held in bytes from `0x7F` up can be disallowed, so
#' `check_disallowed_chars()` runs only on the elements holding such a byte,
#' found in one vectorised pass; the rest are `FALSE`. A data file or
#' `locations.csv` is checked line by line or value by value, and running the
#' per-character check on every one of a million lines took most of
#' `dataset_test()`'s time.
#'
#' When every element splits into the same number of characters, more than
#' one, `simplify2array()` returns a matrix, and then `test_expect_allowed_text()`
#' reports by position in that matrix. That case is passed to the original
#' per-element code whenever anything is flagged, so the result is the same.
#'
#' @param object Vector to check
#' @param exceptions Allowed non-ASCII characters, as one string
#' @return A list, or a vector when `simplify2array()` would give one, whose
#'   `i`th element is `TRUE` at each disallowed character of `object[[i]]`
#' @noRd
util_disallowed_chars_by_element <- function(object, exceptions) {

  per_element <- function() {
    object %>% lapply(check_disallowed_chars, exceptions = exceptions) %>% simplify2array()
  }

  if (!is.character(object)) return(per_element())

  # `0x7F` (DEL) is ASCII but `check_disallowed_chars()` does not allow it
  candidates <- which(
    stringi::stri_enc_isascii(object) %in% FALSE |
      grepl("\177", object, fixed = TRUE, useBytes = TRUE)
  )

  if (length(candidates) == 0) return(rep(FALSE, length(object)))

  # Number of pieces `util_split_chars()` gives each element: characters, or
  # bytes for text that is not valid UTF-8; `NA` is one piece
  valid <- validUTF8(object)
  n_chars <- ifelse(
    is.na(object), 1L,
    ifelse(valid, nchar(object, type = "chars", allowNA = TRUE), nchar(object, type = "bytes"))
  )
  if (length(unique(n_chars)) == 1 && n_chars[1] > 1) return(per_element())

  disallowed <- as.list(rep(FALSE, length(object)))
  disallowed[candidates] <- lapply(object[candidates], check_disallowed_chars, exceptions = exceptions)
  disallowed
}


#' Split a string into characters
#'
#' Falls back to splitting on bytes when the input is not valid UTF-8, so that
#' text this check exists to catch cannot make the check itself error.
#'
#' @param x A length-1 character vector
#' @return Character vector of the individual characters in `x`
#' @keywords internal
util_split_chars <- function(x) {
  strsplit(x, "", useBytes = !validUTF8(x))[[1]]
}


colour_characters <- function(x, i = NULL) {

  # Split per character, not per byte. Splitting on bytes wrapped the escape
  # codes around the halves of a multi-byte character, so reporting a
  # non-ASCII character produced invalid UTF-8 -- which then errored in
  # whatever tried to print or trim the message.
  chars <- util_split_chars(x)

  # Wrapper around characters to print as colour
  # obtained from crayon::red(x)
  if (!is.null(i))
    chars[i] <- sprintf("\033[31m%s\033[39m", chars[i])

  paste0(chars, collapse = "")
}


# Cache for `util_allowed_characters()`. The schema is a 500-line YAML file and
# `check_disallowed_chars()` runs once per line of every `metadata.yml`, so the
# set must be built once per session rather than once per call.
character_cache <- new.env(parent = emptyenv())


#' The characters allowed outside ASCII
#'
#' Built from the `allowed_characters` section of the schema, which is the single
#' global definition of what is permitted — see
#' `inst/support/traits.build_schema.yml`. It is deliberately not configurable
#' per dataset: one database, one answer.
#'
#' Letters come from **ranges** rather than a hand-written list. Enumerating them
#' individually is what left 14 letters allowed in lower case but not upper, so
#' that `Ósvaldsson` was reported while `ósvaldsson` would not have been. Ranges
#' contribute only their letters, so a symbol that happens to share the range
#' has to be admitted deliberately under `symbols`.
#'
#' @return A length-1 string containing every allowed non-ASCII character
#' @keywords internal
util_allowed_characters <- function() {

  if (!is.null(character_cache$allowed)) {
    return(character_cache$allowed)
  }

  spec <- get_schema(subsection = "allowed_characters")
  from_hex <- function(x) vapply(strtoi(x, base = 16L), intToUtf8, character(1))

  from_ranges <- unlist(lapply(
    names(spec$letter_ranges$values),
    function(range) {
      ends <- strtoi(strsplit(range, "-", fixed = TRUE)[[1]], base = 16L)
      chars <- vapply(seq(ends[1], ends[2]), intToUtf8, character(1))
      # `\p{L}` rather than `[[:alpha:]]`, which is locale-dependent and matches
      # ASCII only under a C locale.
      chars[grepl("^\\p{L}$", chars, perl = TRUE)]
    }
  ))

  allowed <- c(from_ranges, from_hex(names(spec$letters$values)),
               from_hex(names(spec$symbols$values)))

  # Unicode calls the ordinal indicators and GREEK SMALL LETTER MU letters, so
  # the ranges would otherwise admit them; they occur only as look-alikes for a
  # symbol.
  allowed <- setdiff(unique(allowed), from_hex(names(spec$never_allowed$values)))

  character_cache$allowed <- paste(allowed, collapse = "")
  character_cache$allowed
}


check_disallowed_chars <- function(x, exceptions = util_allowed_characters()) {

  allowed_chars <- util_split_chars(exceptions)

  # Compared whole character against whole character. This used to flatten
  # `exceptions` into an unordered bag of bytes and allow a character when each
  # of its bytes appeared *somewhere* in that bag, which let 1,671 code points
  # through: the 49-character exception list yields only 47 distinct bytes, so
  # anything reassembled from them passed. `ñ`, `É`, `Ø`, `º`, `≠`, `…`, `‰` and
  # a non-breaking space were all silently accepted (#233).
  #
  # Returns one value per character, not per byte, so positions line up with
  # `colour_characters()`.
  vapply(
    util_split_chars(x),
    function(char) {
      bytes <- charToRaw(char)

      # ASCII is always allowed, whatever the exception list says
      if (all(bytes < 0x7F)) {
        return(FALSE)
      }

      # `util_split_chars()` falls back to splitting on bytes for input that is
      # not valid UTF-8, so `char` can be a lone continuation byte. Those are
      # exactly the mojibake this check exists to catch, and comparing them as
      # strings is not meaningful, so treat them as disallowed.
      if (!validUTF8(char)) {
        return(TRUE)
      }

      !(char %in% allowed_chars)
    },
    logical(1),
    USE.NAMES = FALSE
  )
}


test_expect_list_elements_contains_names <- function(object, expected, info) {
  for (i in seq_along(object))
    test_expect_contains(names(object[[i]]), expected, info = paste(info, i))
  invisible(object)
}


test_expect_list_elements_allowed_names <- function(object, allowed, info, label) {
  for (i in seq_along(object))
    test_expect_allowed(names(object[[i]]), allowed, info = paste(info, i), label = "field names")
  invisible(object)
}


test_expect_list_elements_exact_names <- function(object, expected, info) {
  for (i in seq_along(object)) {
    test_expect_contains(names(object[[i]]), expected, info = paste(info, i))
    test_expect_allowed(names(object[[i]]), expected, info = paste(info, i), label = "field names")
  }
  invisible(object)
}


#' Fields of a `metadata.yml` list section that have no value
#'
#' An empty field (`replicates:` with nothing after it, or `~`) reads as `NULL`,
#' and an empty collection (`[]` or `{}`) as a zero-length list.
#' `traits.use::convert_list_to_df2()` turns either into a zero-length column,
#' which recycles the entry's other columns down to zero rows, so the whole entry
#' is dropped from the build without a message (#307). An explicit `.na` is a
#' value, checked like any other, so it is not reported.
#'
#' @param entries A list section of `metadata.yml`, such as `traits`
#' @return A character vector naming each empty field and its entry; empty if
#'   there are none
#' @keywords internal
util_list_empty_fields <- function(entries) {

  if (!is.list(entries)) {
    return(character(0))
  }

  # Name an entry by the field a curator would search the file for
  describe <- function(entry, i) {
    for (field in c("var_in", "context_property", "find", "trait_name", "key", "last_name")) {
      x <- entry[[field]]
      if (length(x) == 1 && !is.na(x)) {
        return(sprintf("entry %d (%s: %s)", i, field, x))
      }
    }
    sprintf("entry %d", i)
  }

  out <- character(0)
  for (i in seq_along(entries)) {
    entry <- entries[[i]]
    if (!is.list(entry)) next
    label <- describe(entry, i)
    empty <- names(entry)[lengths(entry) == 0]
    out <- c(out, sprintf("%s `%s`", label, empty))
    # A context's `values` are entries of their own, converted the same way
    if (is.list(entry[["values"]])) {
      out <- c(out, sprintf("%s, values %s", label, util_list_empty_fields(entry[["values"]])))
    }
  }
  out
}


test_expect_dataframe_valid <- function(data, info, label) {
  test_expect_not_NA(colnames(data), info, label)
  test_expect_allowed_text(colnames(data), is_col_names = TRUE, info = info, label = label)
  test_expect_unique(colnames(data), info, label)
  test_expect_true(is.data.frame(data), info = sprintf("%s - is not a dataframe", info))
}


test_expect_dataframe_named <- function(data, expected_colnames, info, label) {
  test_expect_dataframe_valid(data, info, label)
  test_expect_named(data, expected_colnames, info = info, label = label)
}


test_expect_dataframe_names_contain <- function(data, expected_colnames, info, label) {
  test_expect_dataframe_valid(data, info, label)
  test_expect_contains(names(data), expected_colnames, info = info)
}



test_expect_list <- function(data, info) {
  test_expect_true("list" %in% class(data), info = sprintf("%s - is not a list", info))
}


test_expect_list_names_valid <- function(data, info, label) {
  test_expect_list(data, info)
  test_expect_not_NA(names(data), info = info, label = paste0("names of ", label))
  test_expect_unique(names(data), info = info, label = paste0("names of ", label))
}


test_expect_list_names_exact <- function(data, expected_names, info, label) {
  test_expect_list_names_valid(data, info, label = label)
  test_expect_named(data, expected_names, info = info, label = label)
}


test_expect_list_names_allowed <- function(data, allowed_names, info, label) {
  test_expect_list_names_valid(data, info, label = label)
  test_expect_named(data, info = info, label = label)
  test_expect_allowed(names(data), allowed_names, info = info, label = label)
}


test_expect_list_names_contain <- function(data, expected_names, info, label) {
  test_expect_list_names_valid(data, info, label = label)
  test_expect_named(data, info = info, label = label)
  test_expect_contains(names(data), expected_names, info = info)
}


test_build_dataset <- function(
  path_metadata, path_data, info, definitions, unit_conversions, schema, resource_metadata, taxon_list,
  data = NULL, custom_R_code = NULL) {

  # Test it builds with no errors
  test_expect_no_error(
    build_config <- dataset_configure(path_metadata, definitions),
    info = "`dataset_configure`"
  )

  test_expect_no_error(
    build_dataset_raw <- dataset_process_worker(
      path_data, build_config, schema, resource_metadata, unit_conversions,
      data = util_custom_code_output_to_reuse(data, custom_R_code, build_config)
    ),
    info = "`dataset_process`"
  )

  test_expect_no_error(
    build_dataset <- dataset_update_taxonomy(build_dataset_raw, taxon_list),
    info = "`dataset_update_taxonomy`"
  )

  test_expect_structure(build_dataset, info, schema, definitions, single_dataset = TRUE)

  build_dataset
}


#' The data `dataset_test()` has already put through `custom_R_code`, if the build would do the same
#'
#' `dataset_test()` reads the data and runs the dataset's `custom_R_code`
#' before it builds the dataset, and the build would do both again. When the
#' code the build reads from `metadata.yml` is the code the test ran,
#' `process_custom_code()` treats the two alike and the build can start from
#' the test's result. Otherwise the build reads the file itself.
#'
#' The build then runs the code once rather than twice. The result is the same
#' for code that depends only on the data, as a reproducible build requires;
#' code that draws random numbers or keeps state between runs is run once.
#'
#' @param data The test's data after `custom_R_code`, or `NULL` if the code
#'   failed or was not run
#' @param custom_R_code The `custom_R_code` the test ran
#' @param build_config The dataset's configuration, from [dataset_configure()]
#' @return `data`, or `NULL`
#' @noRd
util_custom_code_output_to_reuse <- function(data, custom_R_code, build_config) {

  # What `process_custom_code()` acts on: whether there is any code, and the
  # text it parses. The test reads `metadata.yml` with `yaml::read_yaml()` and
  # the build with `read_metadata()`, which hand inline code over differently
  # but give the same text to parse
  key <- function(txt) {
    if (is.null(txt)) return(list("none"))
    if (length(txt) != 1) return(NULL)
    if (is.na(txt) || nchar(txt) == 0) return(list("none"))
    if (is.null(attr(txt, "custom_R_code_file")) && util_custom_code_is_file(txt)) return(NULL)
    list(util_custom_code_text(txt))
  }

  test_key <- key(custom_R_code)
  build_key <- key(build_config[["metadata"]][["dataset"]][["custom_R_code"]])

  if (is.null(data) || is.null(test_key) || !identical(test_key, build_key)) {
    return(NULL)
  }

  data
}


test_expect_structure <- function(data, info, schema, definitions, single_dataset = TRUE) {

  vars_database <- schema$database$elements %>% names()

  vars_tables <-
    vars_database %>%
    subset(., !(. %in% c(
      "definitions", "schema", "sources", "metadata",
      "build_info", "taxonomic_updates", "taxa")))

  # Test lists have the right objects
  comparison <- vars_database

  test_expect_list_names_exact(data, comparison, info, label = "output tables")

  # Test structure of tables
  for (v in vars_tables) {
    comparison <- schema$database$elements[[v]]$elements %>% names()
    test_expect_dataframe_named(data[[v]], comparison, info = info, label = paste0(v, " table column names"))
  }

  # Test that minimum expected columns are in `taxa` and `taxonomic_updates` tables
  test_expect_contains(names(data[["taxa"]]), c("taxon_name", "taxon_rank"), info = paste0(info, "\tnames of `taxa` table"))
  test_expect_contains(
    names(data[["taxonomic_updates"]]),
    c("dataset_id", "original_name", "aligned_name", "taxon_name", "taxonomic_resolution"),
    info = paste0(info, "\tnames of `taxonomic_updates` table")
  )

}


## A helper function to determine if this is being run as part of a test
is_testing_env <- function() {
  # Calling scope
  tb <- .traceback(x = 0)

  # Check if called in `testthat` or interactive
  if (any(unlist(lapply(tb, function(x) any(grepl("test_env", x)))))) {
    return(TRUE)
  } else {
    return(FALSE)
  }
}
