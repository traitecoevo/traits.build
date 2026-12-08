# `dataset_test()` hands its build the data it has already put through
# `custom_R_code`, and two per-row helpers now work once per distinct value.
# Each must give exactly what it gave before.

schema <- get_schema()
resource_metadata <- get_schema("config/metadata.yml", "metadata")
definitions <- get_schema("config/traits.yml", "traits")
unit_conversions <- traits.build:::get_unit_conversions("config/unit_conversions.csv")

test_that("building from data already through custom_R_code gives the same dataset", {
  for (id in sprintf("Test_2023_%d", 1:9)) {
    path <- file.path("examples", id)
    config <- dataset_configure(file.path(path, "metadata.yml"), definitions)
    data_file <- file.path(path, "data.csv")

    from_file <- dataset_process(data_file, config, schema, resource_metadata, unit_conversions)
    data <- util_read_data(data_file) %>%
      process_custom_code(config$metadata[["dataset"]][["custom_R_code"]])()
    from_data <- dataset_process_worker(data_file, config, schema, resource_metadata, unit_conversions,
                                        data = data)

    from_file$build_info <- from_data$build_info <- NULL
    expect_identical(from_data, from_file, info = id)
  }
})

test_that("a build given the test's data does not run custom_R_code again", {
  path <- file.path("examples", "Test_2023_1")
  config <- dataset_configure(file.path(path, "metadata.yml"), definitions)
  data <- util_read_data(file.path(path, "data.csv")) %>%
    process_custom_code(config$metadata[["dataset"]][["custom_R_code"]])()
  # Code that fails if it runs: reused data must not pass through it
  config$metadata$dataset$custom_R_code <- "stop(\"custom_R_code ran again\")"
  reused <- util_custom_code_output_to_reuse(data, config$metadata$dataset$custom_R_code, config)
  expect_identical(reused, data)
  expect_no_error(
    dataset_process_worker(file.path(path, "data.csv"), config, schema, resource_metadata, unit_conversions,
                           data = reused)
  )
  expect_error(
    dataset_process(file.path(path, "data.csv"), config, schema, resource_metadata, unit_conversions),
    "custom_R_code ran again"
  )
})

test_that("the date format is checked before data passed in are used", {
  path <- file.path("examples", "Test_2023_1")
  config <- dataset_configure(file.path(path, "metadata.yml"), definitions)
  config$metadata$dataset$collection_date_format <- "no such format"
  expect_identical(
    tryCatch(dataset_process(file.path(path, "data.csv"), config, schema, resource_metadata, unit_conversions),
             error = conditionMessage),
    tryCatch(dataset_process_worker(file.path(path, "data.csv"), config, schema, resource_metadata, unit_conversions,
                                    data = stop("data were used")),
             error = conditionMessage)
  )
})

test_that("the build reuses the test's data only when it would run the same code", {
  config <- function(code) list(metadata = list(dataset = list(custom_R_code = code)))
  data <- tibble::tibble(x = 1)
  from_file <- structure("data$x <- 1; data", custom_R_code_file = "code.R")

  expect_identical(util_custom_code_output_to_reuse(data, "data", config("data")), data)
  expect_identical(util_custom_code_output_to_reuse(data, NULL, config(NA)), data)
  expect_identical(util_custom_code_output_to_reuse(data, "", config(NULL)), data)
  expect_identical(util_custom_code_output_to_reuse(data, from_file, config(from_file)), data)

  expect_null(util_custom_code_output_to_reuse(NULL, "data", config("data")))
  expect_null(util_custom_code_output_to_reuse(data, "data", config("data %>% head()")))
  expect_null(util_custom_code_output_to_reuse(data, "data", config(NA)))
  expect_null(util_custom_code_output_to_reuse(data, c("a", "b"), config(c("a", "b"))))
  # A file name the test could not read is never treated as code
  expect_null(util_custom_code_output_to_reuse(data, "code.R", config("code.R")))
  # Inline code is squashed onto one line before it is parsed, file code is not
  multi_line <- structure("x <- 1\ndata", custom_R_code_file = "code.R")
  expect_null(util_custom_code_output_to_reuse(data, "x <- 1\ndata", config(multi_line)))
})

test_that("the test's and the build's readings of inline code count as the same code", {
  f <- tempfile(fileext = ".yml")
  writeLines(c("dataset:", "  custom_R_code: '", "    data |>", "      head(2)", "  '", "  collection_date: 2020"), f)
  test_txt <- yaml::read_yaml(f)$dataset$custom_R_code
  build_txt <- read_metadata(f)$dataset$custom_R_code
  data <- tibble::tibble(x = 1:3)
  expect_identical(
    util_custom_code_output_to_reuse(data, test_txt, list(metadata = list(dataset = list(custom_R_code = build_txt)))),
    data
  )
  expect_identical(process_custom_code(test_txt)(data), process_custom_code(build_txt)(data))
})

test_that("util_check_disallowed_chars() gives what checking each value's bytes gave", {
  reference <- function(object) {
    f <- function(x) !(charToRaw(x) < 0x7F)
    object %>% lapply(f) %>% lapply(any) %>% unlist()
  }
  invalid <- rawToChar(as.raw(c(0x61, 0xe9, 0x62)))
  pool <- c("a", "", NA, "1.5", "café", "≤", "del\177", invalid, "x y", "~")
  set.seed(5)
  for (k in 1:200) {
    x <- sample(pool, sample(1:10, 1), replace = TRUE)
    expect_identical(util_check_disallowed_chars(x), reference(x))
    names(x) <- sample(letters, length(x), replace = TRUE)
    expect_identical(util_check_disallowed_chars(x), reference(x))
  }
  expect_identical(util_check_disallowed_chars(character(0)), reference(character(0)))
})

test_that("util_extract_list_element() gives what looking up every element gave", {
  reference <- function(i, my_list, var) {
    i %>% lapply(function(x) my_list[[x]][[var]]) %>% lapply(util_replace_null) %>% unlist()
  }
  defs <- list(
    a = list(units = "mm", type = "numeric", n = 1L),
    b = list(type = "categorical", n = 2L),
    c = list(units = "m", type = "numeric", n = c(x = 3L)),
    d = list(units = c("m", "mm"), type = list("text"), n = factor("z"))
  )
  set.seed(6)
  for (k in 1:100) {
    i <- sample(c(1:4, NA), sample(0:20, 1), replace = TRUE)
    for (var in c("units", "type", "n", "missing")) {
      expect_identical(util_extract_list_element(i, defs, var), reference(i, defs, var))
      expect_identical(util_extract_list_element(names(defs)[i], defs, var), reference(names(defs)[i], defs, var))
    }
  }
  expect_error(util_extract_list_element(c(1, 9), defs, "units"), "subscript out of bounds")
})
