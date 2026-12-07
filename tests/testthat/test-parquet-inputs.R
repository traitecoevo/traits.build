## A dataset's data may be `data.csv`, `data.parquet`, or a folder
## `data.parquet/` of Parquet files; its `locations:` may name a Parquet file;
## and its `custom_R_code` may name an R file (#345).
##
## The tests that matter are the ones asserting that a dataset converted to each
## form builds the same database it built before.

schema <- get_schema()
resource_metadata <- get_schema("config/metadata.yml", "metadata")
definitions <- get_schema("config/traits.yml", "traits")
unit_conversions <- get_unit_conversions("config/unit_conversions.csv")
taxon_list <- read_csv_char("config/taxon_list.csv")

tables <- c("traits", "locations", "contexts", "methods", "excluded_data",
            "taxonomic_updates", "taxa", "contributors", "identifiers")

build <- function(metadata_path, data_path) {
  dataset_update_taxonomy(
    dataset_process(
      data_path, dataset_configure(metadata_path, definitions),
      schema, resource_metadata, unit_conversions
    ),
    taxon_list
  )
}

# Copy an example dataset into `<dir>/data/`; returns its folder
copy_example <- function(dataset_id, dir) {
  dir.create(file.path(dir, "data"), showWarnings = FALSE)
  file.copy(file.path("examples", dataset_id), file.path(dir, "data"), recursive = TRUE)
  file.path(dir, "data", dataset_id)
}

# Replace a dataset's `data.csv` with `data.parquet`, written from the csv as
# the build reads it (types guessed), as one file or as a folder of two
as_data_parquet <- function(path, folder = FALSE) {
  data <- util_read_data(file.path(path, "data.csv"))
  out <- file.path(path, "data.parquet")
  if (folder) {
    dir.create(out)
    half <- ceiling(nrow(data) / 2)
    nanoparquet::write_parquet(data[seq_len(half), ], file.path(out, "part-1.parquet"))
    nanoparquet::write_parquet(data[-seq_len(half), ], file.path(out, "part-2.parquet"))
  } else {
    nanoparquet::write_parquet(data, out)
  }
  unlink(file.path(path, "data.csv"))
  out
}

# Rewrite a dataset to hold its locations in a Parquet file
as_locations_parquet <- function(path) {
  metadata_path <- file.path(path, "metadata.yml")
  metadata <- read_metadata(metadata_path)
  metadata$locations <-
    metadata$locations %>%
    process_format_locations(basename(path), schema) %>%
    dplyr::select(dplyr::all_of(c("location_name", "location_property", "value"))) %>%
    dplyr::mutate(value = tidyr::replace_na(value, ".na")) %>%
    tidyr::pivot_wider(names_from = "location_property", values_from = "value")
  attr(metadata$locations, "locations_file") <- "locations.parquet"
  write_metadata(metadata, metadata_path)
  metadata_path
}

# Move a dataset's inline `custom_R_code` to an R file, as written, with
# comments added before and inside it
as_custom_code_file <- function(path) {
  metadata_path <- file.path(path, "metadata.yml")
  metadata <- read_metadata(metadata_path)
  code <- util_custom_code_trim(metadata$dataset$custom_R_code)
  code <- paste(
    "# Moved here from metadata.yml; a comment, which inline code cannot hold",
    "",
    sub("\n", "\n  # a comment inside the code\n", code, fixed = TRUE),
    sep = "\n"
  )
  writeLines(code, file.path(path, "custom_R_code.R"))
  attr(code, "custom_R_code_file") <- "custom_R_code.R"
  metadata$dataset$custom_R_code <- code
  write_metadata(metadata, metadata_path)
  metadata_path
}

has_locations <- function(dataset_id) {
  length(unlist(read_metadata(file.path("examples", dataset_id, "metadata.yml"))$locations)) > 1
}

has_custom_code <- function(dataset_id) {
  !is.na(read_metadata(file.path("examples", dataset_id, "metadata.yml"))$dataset$custom_R_code)
}


test_that("`dataset_data_file()` finds the one data file or folder", {
  dir <- withr::local_tempdir()
  path <- copy_example("Test_2023_1", dir)

  expect_equal(dataset_data_file(path), file.path(path, "data.csv"))

  file.create(file.path(path, "data.parquet"))
  expect_error(dataset_data_file(path), "holds both data.csv and data.parquet", fixed = TRUE)

  unlink(file.path(path, "data.csv"))
  expect_equal(dataset_data_file(path), file.path(path, "data.parquet"))

  unlink(file.path(path, "data.parquet"))
  expect_error(dataset_data_file(path), "holds no data", fixed = TRUE)
  expect_true(is.na(dataset_data_file(path, must_exist = FALSE)))
})


test_that("a dataset converted to Parquet data builds the same database", {
  skip_if_not_installed("nanoparquet")

  for (dataset_id in sprintf("Test_2023_%d", 1:9)) {
    from_csv <- build(file.path("examples", dataset_id, "metadata.yml"),
                      file.path("examples", dataset_id, "data.csv"))

    for (folder in c(FALSE, TRUE)) {
      path <- copy_example(dataset_id, withr::local_tempdir())
      data_path <- as_data_parquet(path, folder = folder)
      expect_equal(dataset_data_file(path), data_path)

      from_parquet <- build(file.path(path, "metadata.yml"), data_path)
      for (table in tables) {
        expect_equal(from_parquet[[table]], from_csv[[table]],
                     info = paste(dataset_id, if (folder) "folder" else "file", table))
      }
    }
  }
})


test_that("the files of a `data.parquet/` folder are read in the order of their names", {
  skip_if_not_installed("nanoparquet")

  dir <- withr::local_tempdir()
  folder <- file.path(dir, "data.parquet")
  dir.create(folder)
  # One file holds a column the other lacks, as a later group of traits might
  nanoparquet::write_parquet(data.frame(x = 3:4, z = c("c", "d")), file.path(folder, "b.parquet"))
  nanoparquet::write_parquet(data.frame(x = 1:2, y = factor(c("a", "b"))), file.path(folder, "a.parquet"))

  data <- util_read_data(folder)
  expect_equal(data$x, 1:4)
  expect_equal(data$y, c("a", "b", NA, NA))
  expect_equal(data$z, c(NA, NA, "c", "d"))
  # A folder named with a trailing separator is still Parquet
  expect_equal(util_read_data(paste0(folder, "/")), data)

  unlink(file.path(folder, c("a.parquet", "b.parquet")))
  expect_error(util_read_data(folder), "holds no .parquet files", fixed = TRUE)
})


test_that("a dataset converted to Parquet locations builds the same database", {
  skip_if_not_installed("nanoparquet")

  for (dataset_id in Filter(has_locations, sprintf("Test_2023_%d", 1:9))) {
    path <- copy_example(dataset_id, withr::local_tempdir())
    metadata_path <- as_locations_parquet(path)

    expect_equal(grep("^locations:", readLines(metadata_path), value = TRUE),
                 "locations: locations.parquet")
    expect_true(file.exists(file.path(path, "locations.parquet")))

    from_yaml <- build(file.path("examples", dataset_id, "metadata.yml"),
                       file.path("examples", dataset_id, "data.csv"))
    from_parquet <- build(metadata_path, file.path(path, "data.csv"))
    for (table in tables) {
      expect_equal(from_parquet[[table]], from_yaml[[table]], info = paste(dataset_id, table))
    }
  }
})


test_that("in a Parquet locations file a null cell drops the property, as an empty one does", {
  skip_if_not_installed("nanoparquet")

  path <- copy_example("Test_2023_1", withr::local_tempdir())
  metadata_path <- as_locations_parquet(path)
  file <- file.path(path, "locations.parquet")

  locations <- nanoparquet::read_parquet(file)
  absent <- locations$location_name == "test_excluded_site"
  # Written back as text, with "" for a property the location does not record
  expect_true(all(vapply(locations, is.character, logical(1))))
  expect_equal(locations$`elevation (m)`[absent], "")

  locations$`elevation (m)`[absent] <- NA
  nanoparquet::write_parquet(locations, file)

  formatted <- process_format_locations(read_metadata(metadata_path)$locations, "Test_2023_1", schema)
  site <- formatted[formatted$location_name == "test_excluded_site", ]
  expect_false("elevation (m)" %in% site$location_property)
  expect_true(is.na(site$value[site$location_property == "latitude (deg)"]))
})


test_that("`custom_R_code` naming a file is read from it, comments and all", {
  path <- copy_example("Test_2023_1", withr::local_tempdir())
  metadata_path <- as_custom_code_file(path)

  # The reference is kept in the yaml, and the code is left in the file
  expect_equal(grep("custom_R_code:", readLines(metadata_path), value = TRUE),
               "  custom_R_code: custom_R_code.R")
  code <- read_metadata(metadata_path)$dataset$custom_R_code
  expect_equal(attr(code, "custom_R_code_file"), "custom_R_code.R")
  expect_match(code, "# a comment inside the code", fixed = TRUE)

  # Writing the metadata again keeps the reference
  write_metadata(read_metadata(metadata_path), metadata_path)
  expect_equal(grep("custom_R_code:", readLines(metadata_path), value = TRUE),
               "  custom_R_code: custom_R_code.R")
})


test_that("a dataset whose `custom_R_code` is moved to a file builds the same database", {
  for (dataset_id in Filter(has_custom_code, sprintf("Test_2023_%d", 1:9))) {
    path <- copy_example(dataset_id, withr::local_tempdir())
    metadata_path <- as_custom_code_file(path)

    from_inline <- build(file.path("examples", dataset_id, "metadata.yml"),
                         file.path("examples", dataset_id, "data.csv"))
    from_file <- build(metadata_path, file.path(path, "data.csv"))
    for (table in tables) {
      expect_equal(from_file[[table]], from_inline[[table]], info = paste(dataset_id, table))
    }
  }
})


test_that("a `custom_R_code` file that is missing, or not yet read, is reported by name", {
  path <- copy_example("Test_2023_1", withr::local_tempdir())
  metadata_path <- as_custom_code_file(path)

  expect_error(process_custom_code("custom_R_code.R"), "names the file custom_R_code.R", fixed = TRUE)

  unlink(file.path(path, "custom_R_code.R"))
  expect_error(read_metadata(metadata_path), "does not exist", fixed = TRUE)
})


test_that("`dataset_test` reports the same on a dataset converted to every new form", {
  skip_if_not_installed("nanoparquet")
  withr::local_options(
    useFancyQuotes = FALSE, cli.unicode = FALSE, crayon.enabled = FALSE,
    width = 120
  )

  dir <- withr::local_tempdir()
  path <- copy_example("Test_2023_1", dir)
  as_data_parquet(path, folder = TRUE)
  as_locations_parquet(path)
  as_custom_code_file(path)
  config <- normalizePath("config")

  # `Test_2023_1` deliberately fails some checks, so what is asserted is that
  # converting it changes nothing: the same checks pass and the same ones fail,
  # and none of the new files is reported as disallowed
  report <- function(path_data) {
    out <- capture.output(
      suppressMessages(
        dataset_test("Test_2023_1", path_config = config, path_data = path_data)
      )
    )
    out <- out[!grepl("^\\[ FAIL|^Backtrace:|^\\s*[0-9]+\\. |^\\s*x\\s*$", out)]
    out <- gsub("\033\\[[0-9]+m", "", out)
    out <- gsub(file.path(path_data, "Test_2023_1"), "<dataset>", out, fixed = TRUE)
    trimws(gsub("data.parquet", "data.csv", out, fixed = TRUE))
  }

  expect_equal(report(file.path(dir, "data")), report("examples"))
})


test_that("pipelines read each dataset's own data and track its code file", {
  skip_if_not_installed("nanoparquet")
  skip_if_not_installed("targets")

  dir <- withr::local_tempdir()
  path <- copy_example("Test_2023_1", dir)
  as_data_parquet(path, folder = TRUE)
  as_custom_code_file(path)
  copy_example("Test_2023_2", dir)
  dir.create(file.path(dir, "config"))
  withr::local_dir(dir)

  suppressMessages(build_setup_pipeline(method = "base"))
  base <- readLines("build.R")
  expect_true(any(grepl('dataset_process("data/Test_2023_1/data.parquet"', base, fixed = TRUE)))
  expect_true(any(grepl('dataset_process("data/Test_2023_2/data.csv"', base, fixed = TRUE)))

  suppressMessages(build_setup_pipeline(method = "targets"))
  expect_silent(parse("_targets.R"))
  manifest <- targets::tar_manifest(callr_function = NULL)
  expect_match(manifest$command[manifest$name == "file_Test_2023_1_data"], "data/Test_2023_1/data.parquet", fixed = TRUE)
  expect_true("file_Test_2023_1_custom_R_code" %in% manifest$name)
  expect_false("file_Test_2023_2_custom_R_code" %in% manifest$name)
  expect_match(manifest$command[manifest$name == "Test_2023_1_config"], "file_Test_2023_1_custom_R_code")
})


test_that("`dataset_replace_disallowed_chars()` refuses a Parquet file", {
  expect_error(
    dataset_replace_disallowed_chars("Test_2023_1", path_data = "examples", files = "data.parquet"),
    "Parquet files cannot be fixed here", fixed = TRUE
  )
})
