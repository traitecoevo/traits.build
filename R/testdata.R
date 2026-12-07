#' Test whether specified `dataset_id` has the correct setup
#'
#' Run tests to ensure that specified `dataset_id` has the correct setup.
#'
#' @param dataset_ids Vector of `dataset_id` for sources to be tested
#' @param path_config Path to folder containing configuration files
#' @param path_data Path to folder containing data files
#' @param reporter `testthat` reporter to use to summarise output
#'
#' @importFrom rlang .data .env
#' @export

dataset_test <-
  function(dataset_ids,
           path_config = "config",
           path_data = "data",
           reporter = testthat::CompactProgressReporter) {

    requireNamespace("testthat", quietly = TRUE)

    # Clean up when done
    Sys.setenv("TESTTHAT_MAX_FAILS" = Inf)

    testthat::with_reporter(
      reporter,
      dataset_test_worker(
        test_dataset_ids = dataset_ids,
        path_config = path_config,
        path_data = path_data
      ),
      start_end_reporter = TRUE
    )
  }


#' Test whether specified `dataset_id` has the correct setup
#'
#' Run tests to ensure that specified `dataset_id` has the correct setup.
#'
#' @param test_dataset_ids Vector of `dataset_id` for sources to be tested
#' @inheritParams dataset_test
#' @param schema Data schema
#' @param definitions Trait defininitons
#' @param unit_conversions Unit conversions, as returned by `get_unit_conversions()`
#' @param resource_metadata Database metadata (`metadata.yml` in the config folder)
#' @param taxon_list Taxon list (`taxon_list.csv` in the config folder)
#' @importFrom testthat test_that
#' @importFrom rlang .data
#' @importFrom stats na.omit
dataset_test_worker <-
  function(test_dataset_ids,
           path_config = "config",
           path_data = "data",
           schema = get_schema(),
           definitions =
             get_schema(file.path(path_config, "traits.yml"), I("traits")),
           # Defaults are evaluated lazily, on first use inside the loop, so
           # each file is read once for the whole run rather than once per
           # dataset. A file that fails to read is retried on the next use, so
           # it is still reported against each dataset rather than aborting.
           unit_conversions =
             get_unit_conversions(file.path(path_config, "unit_conversions.csv")),
           resource_metadata =
             get_schema(file.path(path_config, "metadata.yml"), "metadata"),
           taxon_list = read_csv_char(file.path(path_config, "taxon_list.csv"))
           ) {

    # testthat reporters print a context's failures when it ends, and open one
    # per test file. Nothing here runs from a test file, so open and close one
    # by hand, as `context("end")` did under edition 2.
    reporter <- testthat::get_reporter()
    reporter$start_file("dataset_test")
    testthat::context_start_file("dataset_test")
    on.exit({
      reporter$end_context_if_started()
      reporter$end_file()
    }, add = TRUE)

    # Run tests for each dataset

    for (dataset_id in test_dataset_ids) {

      s <- file.path(path_data, dataset_id)

      test_that(dataset_id, {

        ## Files exist: `metadata.yml`, and the data as `data.csv`,
        ## `data.parquet` or a `data.parquet/` folder of Parquet files
        data_file <- tryCatch(dataset_data_file(s, must_exist = FALSE), error = function(e) e)
        if (inherits(data_file, "error")) {
          test_expect_true(FALSE, info = sprintf("%s\t%s", red(s), conditionMessage(data_file)))
          test_stop_dataset()
        }
        if (is.na(data_file)) data_file <- file.path(s, "data.csv")
        files <- c(data_file, file.path(s, "metadata.yml"))
        for (f in files) {
          test_expect_true(file.exists(f), info = sprintf("%s\tfile does not exist", red(f)))
        }
        if (!all(file.exists(files))) test_stop_dataset()

        ## Metadata, read first: the check of the folder's files below needs it.
        ## A YAML syntax error is reported here, with its line, and ends the
        ## dataset's checks, since all the others need the metadata
        test_expect_no_error(
          metadata <- yaml::read_yaml(files[2]),
          info = paste0(red(files[2]), "\treading the file")
        )

        ## Check for other files
        vals <- c(basename(data_file), "metadata.yml", "raw", "output", "README.md")

        # A dataset whose `locations:` names a csv or Parquet file is allowed to
        # hold it, as is one whose reference lists name a .yml or .bib file, and
        # one whose `custom_R_code` names an R file
        declared <- metadata
        if (util_locations_is_file(declared[["locations"]])) {
          vals <- c(vals, declared[["locations"]])
        }
        if (util_custom_code_is_file(declared[["dataset"]][["custom_R_code"]])) {
          vals <- c(vals, util_custom_code_trim(declared[["dataset"]][["custom_R_code"]]))
        }
        for (type in c("source", "secondary")) {
          if (util_sources_is_file(declared[["source"]][[type]])) {
            vals <- c(vals, declared[["source"]][[type]])
          }
        }

        test_expect_is_in(
          dir(s), vals,
          info = paste0(red(file.path(path_data, dataset_id)), "\tdisallowed files"),
          label = "folder"
        )

        ## The data
        f <- files[1]
        if (util_is_parquet(f)) {
          # Parquet stores each column's type, so there is nothing to misparse
          test_expect_no_error(
            data <- util_read_parquet(f),
            info = paste0(red(f), "\treading the file")
          )
        } else {
          # A row readr cannot parse gives a warning; the check below reports the
          # problems themselves, naming each line
          test_expect_no_error(
            data <- suppressWarnings(
              read_csv(f, col_types = cols(), guess_max = 1e5, progress = FALSE) # Time columns get reformatted
            ),
            info = paste0(red(f), "\treading the file")
          )

          ## Check no issues flagged when parsing file. Every later check would
          ## run on the misread rows, so stop here, as for a file that won't read
          test_expect_true(
            nrow(readr::problems(data)) == 0,
            info = paste0(red(f), "\t", util_format_read_problems(readr::problems(data)))
          )
          if (nrow(readr::problems(data)) > 0) test_stop_dataset()
        }

        test_expect_dataframe_valid(data, info = paste0(red(f), "\tdata"), label = "column names")

        ## Metadata
        f <- files[2]
        test_expect_allowed_text(readLines(f, encoding = "UTF-8"), info = paste0(red(f), "\tmetadata"), label = "metadata")

        # Read here rather than via `read_metadata()`, because the checks below
        # need the yaml exactly as written. A `locations:` entry naming a csv
        # or Parquet file is resolved separately, so both forms are checked the
        # same way from here on.
        if (util_locations_is_file(metadata[["locations"]])) {

          locations_file <- file.path(s, metadata[["locations"]])

          # A csv is checked line by line; a Parquet file, which has no lines,
          # cell by cell, each column's name first
          if (util_is_parquet(locations_file)) {
            locations_text <- tryCatch(
              util_read_parquet(locations_file) %>%
                purrr::imap(~ c(.y, as.character(.x))) %>% unlist(use.names = FALSE),
              error = function(e) character()
            )
          } else {
            locations_text <- readLines(locations_file, encoding = "UTF-8", warn = FALSE)
          }
          test_expect_allowed_text(
            locations_text,
            info = paste0(red(locations_file), "\tlocations"), label = "locations"
          )

          test_expect_no_error(
            metadata[["locations"]] <-
              util_read_locations_file(metadata[["locations"]], f),
            info = paste0(red(locations_file), "\tlocations")
          )
        }

        # The database's own columns of the traits table, which a dataset may
        # set in its `dataset` block and `traits` entries. Added to this
        # dataset's copy of the schema, as `dataset_process()` adds them. An
        # invalid setting fails here, and the checks go on without the columns
        additional_fields <- tryCatch(
          util_additional_traits_table_fields(resource_metadata),
          error = function(e) {
            testthat::expect(
              FALSE,
              sprintf("%s\t%s", red(file.path(path_config, "metadata.yml")), conditionMessage(e))
            )
            character()
          }
        )
        schema <- util_schema_add_traits_table_fields(schema, additional_fields)

        # Reference lists kept in their own file are read in the same way
        for (type in c("source", "secondary")) {
          if (util_sources_is_file(metadata[["source"]][[type]])) {

            sources_file <- file.path(s, metadata[["source"]][[type]])

            test_expect_allowed_text(
              readLines(sources_file, encoding = "UTF-8", warn = FALSE),
              info = paste0(red(sources_file), "\tsource"), label = "source"
            )

            test_expect_no_error(
              metadata[["source"]][[type]] <-
                util_read_sources_file(metadata[["source"]][[type]], f),
              info = paste0(red(sources_file), "\tsource")
            )
          }
        }

        if (!is.null(metadata[["identifiers"]])) {
          test_expect_list_names_exact(
            metadata, schema$metadata$elements %>% names(),
            info = red(f), label = "metadata sections"
          )
        } else {
          test_expect_list_names_allowed(
            metadata, schema$metadata$elements %>% names(),
            info = red(f), label = "metadata sections"
          )
        }

        ## Check no field of a list entry is left without a value
        # An empty field drops its whole entry from the build without a message,
        # and from the checks below, which read the entries the same way (#307).
        # `source` is keyed by type, each holding one reference or a list of them
        sources <- metadata[["source"]]
        if (is.list(sources)) {
          sources <- unname(unlist(
            lapply(sources, function(x) if (is.null(names(x))) x else list(x)),
            recursive = FALSE
          ))
        }
        sections <- c(
          sapply(c("traits", "substitutions", "contexts", "identifiers",
                   "taxonomic_updates", "exclude_observations"),
                 function(section) metadata[[section]], simplify = FALSE),
          list(
            "contributors data_collectors" = metadata[["contributors"]][["data_collectors"]],
            source = sources
          )
        )
        for (section in names(sections)) {
          empty <- util_list_empty_fields(sections[[section]])
          test_expect_true(
            length(empty) == 0,
            info = sprintf(
              "%s\t%s - field(s) with no value, which drop their entry from the build: %s",
              red(f), section, paste(empty, collapse = "; ")
            )
          )
        }

        ## Custom R code, read from the file it names if it names one
        txt <- metadata[["dataset"]][["custom_R_code"]]
        if (util_custom_code_is_file(txt)) {
          code_file <- file.path(s, util_custom_code_trim(txt))
          test_expect_no_error(
            txt <- util_read_custom_code_file(txt, f),
            info = paste0(red(code_file), "\t`custom_R_code`")
          )
          test_expect_allowed_text(
            strsplit(txt, "\n", fixed = TRUE)[[1]],
            info = paste0(red(code_file), "\t`custom_R_code`"), label = "custom_R_code"
          )
        }
        # Check that `custom_R_code` is immediately followed by `collection_date`
        test_expect_equal(
          metadata[["dataset"]][which(names(metadata[["dataset"]]) == "custom_R_code") + 1] %>% names(),
          "collection_date",
          info = sprintf("%s\tdataset - the `custom_R_code` field must be followed by `collection_date`", red(f))
        )
        # Apply custom manipulations. The build below starts from this result
        # rather than reading the data and running the code a second time
        custom_code_ran <- FALSE
        test_expect_no_error(
          {
            data <- process_custom_code(txt)(data)
            custom_code_ran <- TRUE
          },
          info = paste0(red(f), "\t`custom_R_code`")
        )

        ## Source
        test_expect_list_names_valid(metadata[["source"]], info = sprintf("%s\tsource", red(f)), label = "field names")

        # Read leniently, so an entry in the old shape is reported here (and
        # again when the build refuses it) rather than stopping the checks
        sources_flat <- util_flatten_sources(metadata[["source"]], strict = FALSE)
        source_types <- names(schema$metadata$elements$source$values)

        test_expect_contains(sources_flat$type, "dataset", info = paste0(red(f), "\tsource"))

        test_expect_true(
          sum(sources_flat$type == "dataset") <= 1,
          info = paste0(red(f), "\tsources can have max 1 reference of type 'dataset': ", paste(sources_flat$slot, collapse = ", "))
        )

        # Each observation's `source_id` defaults to the `dataset_id`, so the
        # dataset's own reference must carry it as its key for
        # `sources[[source_id]]` to find it
        dataset_key <- sources_flat$key[sources_flat$type == "dataset"]
        test_expect_true(
          length(dataset_key) != 1 || identical(dataset_key, dataset_id),
          info = sprintf(
            "%s\tsource - the `dataset` reference's key `%s` must be the dataset_id, `%s`",
            red(f), paste(dataset_key, collapse = ""), dataset_id)
        )

        test_expect_is_in(
          unique(sources_flat$type), source_types,
          info = paste0(red(f), "\tsource"),
          label = sprintf("reference types (%s)", paste(sprintf("`%s`", source_types), collapse = ", "))
        )

        test_expect_true(
          !any(sources_flat$legacy),
          info = sprintf(
            "%s\tsource - `%s`: not in the expected shape, so the dataset will not build. `dataset` is a single reference; `source` and `secondary` each hold a list of references, one `- key:` item per reference (`primary` is now `dataset`, `original_source` is now `source`; `metadata_convert_sources()` converts the old shapes)",
            red(f), paste(unique(sources_flat$slot[sources_flat$legacy]), collapse = "`, `"))
        )

        vals <- c("key", "bibtype", "author", "title", "year")

        for (k in seq_len(nrow(sources_flat))) {
          test_expect_contains(
            names(sources_flat$entry[[k]]), vals,
            info = sprintf("%s\tsource '%s'", red(f),
                           ifelse(is.na(sources_flat$key[k]), sources_flat$slot[k], sources_flat$key[k]))
          )
        }

        test_expect_unique(
          sources_flat$key,
          info = paste0(red(f), "\tsources"),
          label = "keys"
        )

        ## People
        test_expect_list(metadata[["contributors"]], info = paste0(red(f), "\tcontributors"))

        test_expect_list_names_allowed(
          metadata[["contributors"]],
          schema$metadata$elements$contributors$elements %>% names(),
          info = paste0(red(f), "\tcontributors"), label = "contributor type fields"
        )

        ## Data collectors
        if (!is.na(metadata[["contributors"]][["data_collectors"]][1])) {

          test_expect_list(metadata[["contributors"]][["data_collectors"]], info = paste0(red(f), "\tdata_collectors"))
          vars <- schema$metadata$elements$contributors$elements$data_collectors$elements %>% names()

          for (i in seq_along(metadata[["contributors"]][["data_collectors"]])) {
            test_expect_list_names_allowed(
              metadata[["contributors"]][["data_collectors"]][[i]],
              vars,
              info = paste0(red(f), "\tdata_collector ", i), label = "`data_collector` field names"
            )

            test_expect_contains(
              metadata[["contributors"]][["data_collectors"]][[i]] %>% names(), vars[1:4],
              info = sprintf("%s\tdata_collector %s", red(f), i)
            )
          }
        }

        ## Dataset curators
        test_expect_true(
          !is.null(metadata[["contributors"]][["dataset_curators"]]),
          info = sprintf("%s\tcontributors - `dataset_curators` is missing", red(f))
        )
        test_expect_type(
          metadata[["contributors"]][["dataset_curators"]], "character",
          info = paste0(red(f), "\tcontributors"), label = "`dataset_curators`"
        )

        ## Assistants
        if (!is.null(metadata[["contributors"]][["assistants"]][1]))
          test_expect_type(
            metadata[["contributors"]][["assistants"]], "character",
            info = paste0(red(f), "\tcontributors"), label = "`assistants`"
          )

        ## Dataset
        test_expect_list_names_allowed(
          metadata[["dataset"]],
          schema$metadata$elements$dataset$values %>% names(),
          info = paste0(red(f), "\tdataset"), label = "`dataset` field names"
        )

        test_expect_type(
          metadata[["dataset"]][["data_is_long_format"]], "logical",
          info = paste0(red(f), "\tdataset"), label = "`data_is_long_format`"
        )

        test_expect_true(
          length(metadata[["dataset"]][["collection_date_format"]]) <= 1,
          info = paste0(red(f), "\tdataset - write `collection_date_format` as one space-separated value, such as `dmy my y`")
        )

        test_expect_no_error(
          util_check_collection_date_format(metadata[["dataset"]][["collection_date_format"]]),
          info = paste0(red(f), "\tdataset - `collection_date_format`")
        )

        test_expect_no_error(
          util_check_collection_date_timezone(metadata[["dataset"]][["collection_date_timezone"]]),
          info = paste0(red(f), "\tdataset - `collection_date_timezone`")
        )

        test_expect_type(
          metadata[["dataset"]], "list",
          info = paste0(red(f), "\tdataset"), label = "metadata"
        )

        ## Identifiers
        # A dataset may declare several identifiers, so `metadata$identifiers`
        # is a list and `is.na()` on it returns one value per element
        if ("identifiers" %in% names(metadata) & !all(is.na(metadata[["identifiers"]]))) {

          test_expect_no_error(
            identifiers <-
              metadata$identifiers %>%
              process_format_identifiers(dataset_id, schema),
            info = paste0(red(f), "\tidentifiers"), warnings_fail = TRUE
          )

          test_expect_list_elements_exact_names(
            metadata$identifiers,
            schema$metadata$elements$identifiers$elements %>% names(),
            info = paste0(red(f), "\tidentifiers")
          )
        }

        ## Locations

        test_expect_no_error(
          locations <-
            metadata$locations %>%
            process_format_locations(dataset_id, schema) %>%
            process_add_all_columns(names(schema[["database"]][["elements"]][["locations"]][["elements"]])),
          info = paste0(red(f), "\tlocations"), warnings_fail = TRUE
          )

        if (nrow(locations) > 0) {

          # An inline `locations:` block has to be a list of lists. Locations
          # read from a csv file were validated as a table when they were read,
          # so there is nothing list-shaped to check
          if (!is.data.frame(metadata[["locations"]])) {

            test_expect_list(metadata[["locations"]], info = paste0(red(f), "\tlocations"))

            # Each expectation costs a few milliseconds, which for a dataset
            # with one location per record (`AVH_2026` has 162,469) is minutes,
            # so find the offending locations first and test only those (#129)
            is_list <- vapply(metadata[["locations"]], function(x) "list" %in% class(x), logical(1))

            for (v in names(metadata$locations)[!is_list]) {
              test_expect_list(metadata[["locations"]][[v]], info = paste0(red(f), "\tlocation ", v))
            }
          }

          test_expect_dataframe_names_contain(
            locations,
            c("dataset_id", "location_name", "location_property", "value"),
            info = paste0(red(f), "\tlocations"), label = "field names"
          )

          # Checked on the formatted table, so both forms are checked alike.
          # A location needs either both of 'latitude range (deg)' and
          # 'longitude range (deg)', or both of 'latitude (deg)' and
          # 'longitude (deg)'. As above, only the locations that have neither
          # are tested, so the cost does not scale with the number of locations.
          properties <- split(locations$location_property, locations$location_name)

          has_coordinates <- vapply(properties, function(p) {
            all(c("latitude range (deg)", "longitude range (deg)") %in% p) ||
              all(c("latitude (deg)", "longitude (deg)") %in% p)
          }, logical(1))

          location_names <- unique(locations$location_name)

          for (v in location_names[!has_coordinates[location_names]]) {
            test_expect_contains(
              properties[[v]],
              c("latitude (deg)", "longitude (deg)"),
              info = paste0(red(f), "\tlocation '", v, "'")
            )
          }

          # Check `location_name`'s from metadata are in dataset and vice versa
          test_expect_true(
            !is.null(metadata[["dataset"]][["location_name"]]),
            info = paste0(red(files[2]), "\tdataset - `location_name` is missing")
          )

          test_expect_contains(
            names(data),
            metadata[["dataset"]][["location_name"]],
            info = paste0(
              red(files[2]),
              "\tdataset - `location_name` column not found in data")
          )

          v <- data[[metadata[["dataset"]][["location_name"]]]] %>% unique %>% na.omit
          i <- v %in% location_names
          test_expect_true(
            all(i),
            info = paste0(
              red(f),
              "\tlocations - location names from data file not present in metadata: ",
              v[!i])
          )

          i <- location_names %in% v
          test_expect_true(
            all(i),
            info = paste0(
              red(f),
              "\tlocations - location names from metadata not present in data file: ",
              location_names[!i])
          )
        }

        ## Contexts
        test_expect_no_error(
          contexts <-
            metadata$contexts %>%
            process_format_contexts(dataset_id, data, metadata$traits),
          info = paste0(red(f), "\tcontexts"), warnings_fail = TRUE
        )

        # Check that there are no duplicate `var_in` or `context_property` fields

        if(is.na(metadata[["contexts"]][1])) {
          context_properties <- metadata[["contexts"]]
          context_vars_in <- metadata[["contexts"]]
        } else {
          context_properties <- sapply(metadata[["contexts"]], "[[", "context_property")
          context_vars_in <- sapply(metadata[["contexts"]], "[[", "var_in")
        }

        test_expect_equal(
          context_properties |> duplicated() |> sum(),
          0,
          info = sprintf(
            "%s\tcontexts - duplicate `context_property` values detected: '%s'",
            red(f),
            paste(context_properties[duplicated(context_properties)], collapse = "', '"))
        )
        test_expect_equal(
          context_vars_in |> duplicated() |> sum(),
          0,
          info =  sprintf(
            "%s\tcontexts - duplicate `var_in` values detected: '%s'",
            red(f),
            paste(context_vars_in[duplicated(context_vars_in)], collapse = "', '"))
        )

        # Check context details load
        if (nrow(contexts) > 0) {

          test_expect_dataframe_names_contain(
            contexts,
            c("context_property", "category", "var_in"),
            info = paste0(red(f), "\tcontexts"), label = "field names"
          )


          # Check that unique context `value`'s only have one unique description
          test_expect_equal(
            contexts %>% dplyr::group_by(.data$context_property, .data$value) %>% dplyr::summarise(n = dplyr::n_distinct(.data$description)) %>%
              dplyr::filter(.data$n > 1) %>% nrow(),
            0, info = sprintf(
              "%s\tcontexts - `value`'s should only have one unique description each: '%s'",
              red(f),
              paste(
                contexts %>% dplyr::group_by(.data$context_property, .data$value) %>% dplyr::summarise(n = dplyr::n_distinct(.data$description)) %>%
                  dplyr::filter(.data$n > 1) %>% dplyr::pull(.data$value) %>% unique(),
                collapse = "', '")
            )
          )

          # Check that there are no duplicate `find` fields
          test_expect_equal(
            contexts %>% dplyr::group_by(.data$context_property, .data$find) %>% dplyr::summarise(n = dplyr::n()) %>% dplyr::filter(.data$n > 1) %>%
              nrow(),
            0, info = sprintf(
              "%s\tcontexts - duplicate `find` values detected: '%s'",
              red(f),
              paste(
                contexts %>% dplyr::group_by(.data$context_property, .data$find) %>% dplyr::summarise(n = dplyr::n()) %>% dplyr::filter(.data$n > 1) %>%
                  dplyr::pull(.data$find) %>% unique(),
                collapse = "', '")
            )
          )

          for (i in seq_along(metadata$contexts)) {

            vals <- metadata$contexts[[i]][["values"]]

            if (!is.null(vals)) {

              for (s in seq_along(vals)) {

                # Check that no `find` values are NA
                if (!is.null(vals[[s]][["find"]])) {
                  test_expect_false(
                    is.na(vals[[s]][["find"]]),
                    info = paste0(red(f),
                      sprintf(
                        "\tcontexts - `find` value in the `context_property` '%s' should not be NA\n\tPlease replace NAs with desired value using `custom_R_code`",
                        metadata$contexts[[i]][["context_property"]]))
                  )
                }

                # Check that there are no `find` fields without accompanying `value` fields
                test_expect_false(
                  !is.null(vals[[s]][["find"]]) && is.null(vals[[s]][["value"]]),
                  info = paste0(red(f),
                    sprintf(
                      "\tcontexts - `find: %s` in the `context_property` '%s' is not accompanied by a `value` field",
                      vals[[s]][["find"]], metadata$contexts[[i]][["context_property"]]))
                )

                # Check that there are no `description` fields with NA `value` fields
                if (!is.null(vals[[s]][["value"]]) && !is.null(vals[[s]][["description"]])) {
                  test_expect_false(
                    !is.na(vals[[s]][["description"]]) && is.na(vals[[s]][["value"]]),
                    info = paste0(red(f),
                      sprintf(
                        "\tcontexts - `description: %s` in the `context_property` '%s' should not be accompanied by an NA `value` field\n\tPlease use `custom_R_code` to assign a proper value to NA fields",
                        vals[[s]][["description"]], metadata$contexts[[i]][["context_property"]]))
                  )
                }

                # Check that there are no `description` fields without accompanying `find` and `value` fields
                test_expect_false(
                  !is.null(vals[[s]][["description"]]) && is.null(vals[[s]][["find"]]) && is.null(vals[[s]][["value"]]),
                  info = paste0(red(f),
                    sprintf(
                      "\tcontexts - `description: %s` in the `context_property` '%s' is not accompanied by `find` and `value` fields",
                      vals[[s]][["description"]], metadata$contexts[[i]][["context_property"]]
                    )
                  )
                )
              }
            }
          }
        }

        ## Traits

        # A `value_type` or `basis_of_value` in the `dataset` block is the default
        # for every trait that does not declare its own, so a trait only needs
        # the fields the dataset block does not supply (#249)
        test_expect_list_elements_contains_names(
          metadata[["traits"]],
          c("var_in", "unit_in", "trait_name",
            setdiff(c("value_type", "basis_of_value"), names(metadata[["dataset"]]))),
          info = paste0(red(f), "\ttrait")
        )

        test_expect_list_elements_allowed_names(
          metadata[["traits"]],
          c(schema$metadata$elements$traits$elements %>% names(), unique(contexts$var_in)),
          info = paste0(red(f), "\ttrait")
        )

        test_expect_no_error(
          traits <- util_traits_to_df(metadata[["traits"]]),
          info = paste0(red(f), "\ttraits"), warnings_fail = TRUE
        )

        test_expect_true(
          is.data.frame(traits),
          info = paste0(red(f), "\ttraits - metadata cannot be converted to a dataframe")
        )

        # `omit_values` is optional, so it is checked only where a trait sets it: its
        # shape, then whether each value matches anything. One expectation for each,
        # covering every trait, rather than one per trait.
        if (is.list(metadata[["traits"]])) {
          omit_declared <- purrr::keep(metadata[["traits"]], ~ is.list(.x) && !is.null(.x[["omit_values"]]))
          if (length(omit_declared) > 0) {
            omit_invalid <- !vapply(omit_declared, function(x) util_omit_values_valid(x[["omit_values"]]), logical(1))
            test_expect_true(
              !any(omit_invalid),
              info = sprintf(
                paste0(
                  "%s\ttraits - `omit_values` must be a single string or number, or a list of them: '%s'. ",
                  "Quote values YAML would otherwise read as true, false or missing, such as \"no\", \"n\" or \".na\""
                ),
                red(f),
                paste(vapply(omit_declared[omit_invalid], function(x) as.character(x[["var_in"]])[1], character(1)),
                      collapse = "', '")
              )
            )

            # Each value must match some value of its trait in the data, or it omits
            # nothing. Compared as the build compares them, with the data after
            # `custom_R_code`, and in long format on the trait's own rows. Skipped: an
            # entry of the wrong shape (reported above), one without a trait (never
            # built) and one whose column is missing (reported below).
            omit_long <- isTRUE(metadata[["dataset"]][["data_is_long_format"]])
            omit_long_cols <- c(metadata[["dataset"]][["trait_name"]], metadata[["dataset"]][["value"]])
            omit_unmatched <- character()

            for (omit_entry in omit_declared[!omit_invalid]) {
              omit_var_in <- omit_entry[["var_in"]]
              omit_trait <- omit_entry[["trait_name"]]
              if (length(omit_var_in) != 1 || length(omit_trait) != 1 || is.na(omit_trait)) next

              if (!omit_long) {
                omit_trait_values <- data[[omit_var_in]]
              } else if (length(omit_long_cols) == 2 && all(omit_long_cols %in% names(data))) {
                omit_trait_values <-
                  data[[omit_long_cols[2]]][which(data[[omit_long_cols[1]]] == omit_var_in)]
              } else {
                omit_trait_values <- NULL
              }
              if (is.null(omit_trait_values)) next

              omit_match <- process_omit_values_match(omit_trait_values, omit_entry[["omit_values"]])
              if (all(omit_match$matched)) next

              omit_no_values <- all(is.na(omit_trait_values))
              omit_number_in_text <- !omit_no_values && is.character(omit_trait_values) &&
                any(vapply(as.list(omit_entry[["omit_values"]]), is.numeric, logical(1))[!omit_match$matched])

              omit_unmatched <- c(omit_unmatched, sprintf(
                "trait '%s', column '%s': '%s'%s%s",
                omit_trait, omit_var_in,
                paste(unique(omit_match$compared[!omit_match$matched]), collapse = "', '"),
                if (omit_no_values) " (the trait has no values in the data)" else "",
                if (omit_number_in_text) {
                  " (a number is compared with a text column as R writes it: quote it, as in \"0.0\", to compare its spelling)"
                } else ""
              ))
            }

            test_expect_true(
              length(omit_unmatched) == 0,
              info = sprintf(
                "%s\ttraits - `omit_values` that match no value of their trait in the data: %s",
                red(f), paste(omit_unmatched, collapse = "; ")
              )
            )
          }
        }

        test_expect_is_in(
          traits$trait_name, definitions$elements %>% names(),
          info = paste0(red(f), "\ttraits"),
          label = "`trait_name`'s"
        )

        # Every trait definition must declare a `type` the build knows, since
        # each check on a trait's values is chosen by type. One expectation for
        # the whole of `traits.yml`, not one per trait.
        unsupported_types <- util_unsupported_trait_types(definitions$elements, schema)
        test_expect_length_zero(
          unsupported_types,
          info = sprintf(
            "%s\ttrait definitions - `type` must be one of %s",
            red(file.path(path_config, "traits.yml")),
            paste(sprintf("'%s'", util_trait_types(schema)), collapse = ", ")
          ),
          label = paste(unsupported_types, collapse = ", ")
        )

        # Check units are found in `unit_conversions.csv`
        # This test is being commented out, because fails anytime columns are read in
        # or anytime there are units not in unit_conversions because they are never converted.

        #units <- read_csv("config/unit_conversions.csv")
        #expect_is_in(
        #  traits$unit_in, units$unit_from,
        #  info = paste0(red(f), "\ttraits"),
        #  label = "`unit_in`'s"
        #)

        # Check no duplicate `var_in`'s

        test_expect_equal(
          traits %>% dplyr::group_by(.data$var_in) %>% dplyr::summarise(n = dplyr::n()) %>%
            dplyr::filter(.data$n > 1) %>% nrow(),
          0,
          info = sprintf(
            "%s\ttraits - duplicate `var_in` values detected: '%s'",
            red(f),
            paste(
              traits %>% dplyr::group_by(.data$var_in) %>% dplyr::summarise(n = dplyr::n()) %>%
                dplyr::filter(.data$n > 1) %>% dplyr::pull(.data$var_in) %>% unique(),
              collapse = "', '")
          )
        )


        # Now that traits loaded, check details of contexts match
        if (nrow(contexts > 0)) {

          # Check they are in context dataset
          test_expect_contains(
            c(names(data), names(traits)),
            unique(contexts$var_in),
            info = paste0(red(files[1]), red(", "), red(files[2]), "\tdata and/or traits metadata")
          )

          unique2 <- function(x) unique(x[!is.na(x)])

          for (j in unique(contexts[["var_in"]])) {

            contextsub <- contexts %>% dplyr::filter(.data$var_in == j)

            # Context values align either with a column of data, or a field on the `traits`
            # entries -- and that field's own declared value can itself name a column of
            # `data` (resolved per record, scoping the context to just those traits) or be
            # the literal value itself, the same as `process_parse_data()` and
            # `process_format_contexts()` both resolve it (#276)
            if (is.null(data[[j]])) {
              v <- traits[[j]] %>% unique2() %>% util_resolve_trait_field_values(data)
            } else {
              v <- data[[j]] %>% unique2()
            }

            # `find` will always be non-NA unless both `find` and `value` fields are missing
            # since `process_format_contexts` replaces NA `find` with `value`
            # Look for context values in `find` column
            i <- v %in% contextsub[["find"]]

            test_expect_true(
              all(i),
              info = ifelse(
                "hms" %in% class(v),
                sprintf(
                  "%s\tcontexts - context values of '%s' from data file not present in metadata contexts: '%s'\n\n'%s' has been detected as a time data type and reformatted\n\t-> Please make sure context metadata matches reformatting",
                  red(f), j, paste(as.character(v)[!i], collapse = "', '"), j),
                sprintf(
                  "%s\tcontexts - context values of '%s' from data file not present in metadata: '%s'",
                  red(f), j, paste(v[!i], collapse = "', '")))
            )

            i <- contextsub[["find"]] %in% v

            test_expect_true(
              all(i),
              info = ifelse(
                !is.null(data[[j]]),
                sprintf(
                  "%s\tcontexts - values of '%s' in metadata not detected in context values from data file: '%s'",
                  red(f), j, paste(contextsub[["find"]][!i], collapse = "', '")),
                sprintf(
                  "%s\tcontexts - values of '%s' in metadata not detected in context values from traits metadata: '%s'",
                  red(f), j, paste(contextsub[["find"]][!i], collapse = "', '"))
              )
            )
          }
        }

        ## Check metadata values are allowed for fields specified in traits metadata
        metadata_fields <- c("entity_type", "value_type", "basis_of_value", "basis_of_record")

        for (field in metadata_fields) {

          if (field %in% names(traits)) {

            not_allowed <- schema[[field]][["values"]] %>% names()
            i <- traits[[field]] %in% names(data) & !(traits[[field]] %in% not_allowed)
            fixed <- traits[[field]][!i] %>% unique()
            cols <- traits[[field]][i] %>% unique()

            # Check fixed values in metadata are allowed
            test_expect_is_in(
              fixed, c("unknown", schema[[field]][["values"]] %>% names),
              info = paste0(red(f), "\ttraits"), label = sprintf("`%s`", field)
            )

            # Check column values are allowed
            if (length(cols) > 0) {
              for (c in cols) {
                test_expect_is_in(
                  stringr::str_split(data[[c]], " ") %>% unlist() %>% unique(), c("unknown", schema[[field]][["values"]] %>% names),
                  info = sprintf("%s\t'%s'", red(files[1]), c),
                  label = sprintf("`%s` column", field)
                )
              }
            }
          }

          ## Check metadata values are allowed for fields specified in dataset metadata
          if (field %in% names(metadata[["dataset"]])) {

            not_allowed <- schema[[field]][["values"]] %>% names()

            # If the metadata field is a column in the data (and not an accepted value of the field)
            if (metadata[["dataset"]][[field]] %in% names(data) & !(metadata[["dataset"]][[field]] %in% not_allowed)) {

              test_expect_is_in(
                stringr::str_split(data[[metadata[["dataset"]][[field]]]], " ") %>% unlist() %>% unique(), c("unknown", schema[[field]][["values"]] %>% names),
                info = sprintf("%s\t'%s'", red(files[1]), metadata[["dataset"]][[field]]),
                label = sprintf("`%s` column", field)
              )

            # Otherwise check fixed value
            } else {

              fields_by_word <- stringr::str_split(metadata[["dataset"]][[field]], " ") %>% unlist()
              test_expect_is_in(
                fields_by_word, c("unknown", schema[[field]][["values"]] %>% names),
                info = paste0(red(f), "\tdataset"), label = sprintf("`%s`", field)
              )

            }
          }
        }

        ## Source id
        # Each observation's `source_id` is the `key` of the reference it was taken
        # from -- the dataset's own (keyed by, and defaulting to, the
        # `dataset_id`) or one of its `source` references -- so that
        # `sources[[source_id]]` returns that reference (#296). Checked after the
        # build below, on the observations the database will hold, in `traits` and
        # `excluded_data`: an observation excluded there still cites its reference,
        # while rows `custom_R_code` filters out, or the build drops without
        # excluding them, cite nothing. If the build fails, the values read
        # from the data stand in.
        source_ids <- dataset_test_source_id_values(metadata, traits, data)
        f_metadata <- f
        check_source_ids <- function(source_ids) {
          keys_by_type <- split(sources_flat$key, sources_flat$type)
          source_keys <- keys_by_type[["source"]]
          linkable_keys <- c(dataset_id, source_keys)

          i <- source_ids %in% keys_by_type[["secondary"]]
          test_expect_true(
            !any(i),
            info = sprintf(
              "%s\tsource - `source_id` values name `secondary` references; a reference that observations are taken from is a source, so move these entries to `source`: '%s'",
              red(f_metadata), paste(source_ids[i], collapse = "', '"))
          )

          unmatched <- source_ids[!i & !source_ids %in% linkable_keys]
          hint <- ifelse(
            any(unmatched %in% sources_flat$slot),
            "; a value such as `secondary_01` is the name of an entry, not its `key`", "")
          test_expect_is_in(
            source_ids[!i], linkable_keys,
            info = paste0(red(f_metadata), "\tsource"),
            label = paste0("`source_id` (each value must be the dataset_id or the `key` of a `source` reference", hint, ")")
          )

          j <- !source_keys %in% source_ids
          test_expect_true(
            !any(j),
            info = sprintf(
              "%s\tsource - no observation's `source_id` names these `source` references (a typo in the data, or the reference is really `secondary`): '%s'",
              red(f_metadata), paste(source_keys[j], collapse = "', '"))
          )
        }

        ## Substitutions

        if (!is.na(metadata[["substitutions"]][1])) {

          # `match` is optional (absent/`"value"` means today's exact whole-value
          # match; `"word"` means word-bounded substring match) -- so each row must
          # *contain* `trait_name`/`find`/`replace` but is only *allowed* to also
          # carry `match`, unlike the other substitution-style blocks below where
          # every field is required on every row.
          required_names <- schema$metadata$elements$substitutions$values %>% names() %>% setdiff("match")
          allowed_names <- schema$metadata$elements$substitutions$values %>% names()
          for (i in seq_along(metadata[["substitutions"]])) {
            test_expect_contains(
              names(metadata[["substitutions"]][[i]]), required_names,
              info = paste0(red(f), "\tsubstitution ", i)
            )
            test_expect_allowed(
              names(metadata[["substitutions"]][[i]]), allowed_names,
              info = paste0(red(f), "\tsubstitution ", i), label = "field names"
            )
          }

          match_values <- sapply(metadata[["substitutions"]], function(s) if (is.null(s[["match"]])) NA_character_ else s[["match"]])
          test_expect_is_in(
            match_values, c("word", "value"),
            info = paste0(red(f), "\tsubstitutions"), label = "`match`'s"
          )

          trait_names <- sapply(metadata[["substitutions"]], "[[", "trait_name")
          test_expect_is_in(
            unique(trait_names), definitions$elements %>% names(),
            info = paste0(red(f), "\tsubstitutions"), label = "`trait_name`'s"
          )
          test_expect_is_in(
            unique(trait_names), unique(traits$trait_name),
            info = paste0(red(f), "\tsubstitutions"), label = "`trait_name`'s"
          )

          test_expect_no_error(
            x <- metadata[["substitutions"]] %>% traits.use::convert_list_to_df2() %>% split(.$trait_name),
            info = paste0(red(f), "\tconverting substitutions to a dataframe and splitting by `trait_name`")
          )

          # Check for allowable values of categorical variables
          for (trait in names(x)) {

            # First check no duplicate combinations of `find`
            test_expect_equal(
              x[[trait]] %>% dplyr::group_by(.data$find) %>% dplyr::summarise(n = dplyr::n()) %>%
                dplyr::filter(.data$n > 1) %>% nrow(),
              0, info = sprintf(
                "%s\tsubstitutions - duplicate `find` values detected: '%s'",
                red(f),
                paste(
                  x[[trait]] %>% dplyr::group_by(.data$find) %>% dplyr::summarise(n = dplyr::n()) %>%
                    dplyr::filter(.data$n > 1) %>% dplyr::pull(.data$find) %>% unique(),
                  collapse = "', '")
              )
            )

            # `match: word` rules for a trait are applied together via a single,
            # sequential `str_replace_all()` call (see `process_word_replace()`),
            # so if one rule's `replace` contains, as a whole word, another rule's
            # `find`, the two rules chain unintentionally -- regardless of the
            # order they're declared in.
            if ("match" %in% names(x[[trait]])) {

              word_rules <- x[[trait]] %>% dplyr::filter(.data$match == "word")

              if (nrow(word_rules) > 1) {

                chained <- character()
                for (a in seq_len(nrow(word_rules))) {
                  for (b in seq_len(nrow(word_rules))) {
                    if (a != b && stringr::str_detect(
                      word_rules[["replace"]][a],
                      stringr::str_c("\\b", stringr::str_escape(word_rules[["find"]][b]), "\\b")
                    )) {
                      chained <- c(chained, sprintf(
                        "'%s' -> '%s' contains '%s'",
                        word_rules[["find"]][a], word_rules[["replace"]][a], word_rules[["find"]][b]
                      ))
                    }
                  }
                }

                test_expect_length_zero(
                  chained,
                  info = sprintf("%s\tsubstitutions - `%s` has chaining `match: word` rules", red(f), trait),
                  label = paste(chained, collapse = "; ")
                )
              }
            }

            # If trait is categorical
            if (!is.null(definitions$elements[[trait]]$allowed_values_levels) && definitions$elements[[trait]]$type == "categorical") {

              # Check replacement values
              to_check <- x[[trait]]$replace %>% unique()
              # A `replace` value may be the canonical term or one of its declared
              # synonyms -- `process_replace_synonyms()` resolves synonyms to their
              # canonical value later in the pipeline, so both are legitimate here.
              allowable <- c(
                definitions$elements[[trait]]$allowed_values_levels %>% names(),
                definitions$elements[[trait]]$allowed_values_levels %>%
                  purrr::map(util_extract_synonyms) %>% unlist(use.names = FALSE),
                NA
              )
              failing <- to_check[!(
                is.na(to_check) |
                  to_check %in% allowable |
                  to_check %>% sapply(util_check_all_values_in, allowable)
              )]
              test_expect_length_zero(
                failing,
                info = sprintf(
                  "%s\tsubstitutions - `%s` has invalid replacement values",
                  red(f), trait),
                label = failing %>% paste(collapse = "', '")
              )
            }

            # A `monthly_presence` trait's replacement values must have the format
            # the build requires of its values: twelve `y`s and `n`s
            if (identical(definitions$elements[[trait]]$type, "monthly_presence")) {
              to_check <- x[[trait]]$replace %>% unique()
              failing <- to_check[!(is.na(to_check) | util_is_monthly_presence(to_check))]
              test_expect_length_zero(
                failing,
                info = sprintf(
                  "%s\tsubstitutions - `%s` has invalid replacement values, which must be twelve `y`s and `n`s",
                  red(f), trait),
                label = failing %>% paste(collapse = "', '")
              )
            }
          }
        }

        ## Taxonomic updates

        if (!is.na(metadata[["taxonomic_updates"]][1])) {

          test_expect_no_error(
            x <- metadata[["taxonomic_updates"]] %>% traits.use::convert_list_to_df2(),
            info = paste0(red(f), "\tconverting `taxonomic_updates` to a dataframe")
          )

          # Check no duplicate `find` values
          test_expect_equal(
            x %>% dplyr::group_by(.data$find) %>% dplyr::summarise(n = dplyr::n()) %>% dplyr::filter(.data$n > 1) %>% nrow(),
            0, info = sprintf(
              "%s\ttaxonomic_updates - duplicate `find` values detected: '%s'",
              red(f),
              paste(
                x %>% dplyr::group_by(.data$find) %>% dplyr::summarise(n = dplyr::n()) %>% dplyr::filter(.data$n > 1) %>%
                  dplyr::pull(.data$find) %>% unique(),
                collapse = "', '")
            )
          )

           test_expect_list_elements_exact_names(
             metadata[["taxonomic_updates"]],
             schema$metadata$elements$taxonomic_updates$values %>% names(),
             info = paste0(red(f), "\ttaxonomic_update")
           )

           taxon_names <- sapply(metadata[["taxonomic_updates"]], "[[", "find")
           test_expect_is_in(
             unique(taxon_names), data[[metadata[["dataset"]][["taxon_name"]]]] %>% unique(),
             info = paste0(red(f), "\ttaxonomic_updates"), label = "`taxon_name`'s"
           )

        }

        # Load identifiers
        if ("identifiers" %in% names(metadata) & !all(is.na(metadata[["identifiers"]]))) {
          identifiers <-
            metadata[["identifiers"]] %>% traits.use::convert_list_to_df2()
        } else {
          identifiers <- list(
            "var_in",
            "identifier_type"
          )
        }
        ## Check that special characters do not make it into the data
        test_expect_no_error(
          parsed_data <- data %>%
            process_parse_data(dataset_id, metadata, contexts, schema, identifiers,
                               definitions[["elements"]], additional_fields = names(additional_fields)),
          info = sprintf("%s\t`process_parse_data`", red(dataset_id)))

        test_expect_allowed_text(
          parsed_data$traits$value, is_data = TRUE,
          info = sprintf("%s", red(files[1]))
        )

        ## Process data so that you can check excluded observations
        parsed_data <-
          parsed_data$traits %>%
          process_add_all_columns(
            c(names(schema[["database"]][["elements"]][["traits"]][["elements"]]),
              "parsing_id", "location_name", "taxonomic_resolution", "methods", "unit_in",
              process_trait_level_column(location_metadata_fields))
          )

        # Set `location_id` and fill location-level fields, as the build does
        parsed_data <- parsed_data %>% process_add_location_metadata(locations)

        ## Excluded observations

        if (!is.na(metadata[["exclude_observations"]][1])) {

          test_expect_list_elements_exact_names(
            metadata[["exclude_observations"]],
            schema$metadata$elements$exclude_observations$values %>% names(),
            info = paste0(red(f), "\texclude_observations")
          )

          test_expect_no_error(
            x <- metadata[["exclude_observations"]] %>%
              traits.use::convert_list_to_df2() %>%
              tidyr::separate_longer_delim("find", delim = ", ") %>%
              dplyr::mutate(find = str_squish(.data$find)),
            info = paste0(red(f), "\tconverting `exclude_observations` to a dataframe")
          )

          # Check no duplicate `find` values
          test_expect_equal(
            x %>% dplyr::group_by(.data$variable, .data$find) %>%
              dplyr::summarise(n = dplyr::n()) %>% dplyr::filter(.data$n > 1) %>% nrow(),
            0, info = sprintf(
              "%s\texclude_observations - duplicate `find` values detected: '%s'",
              red(f),
              paste(
                x %>% dplyr::group_by(.data$variable, .data$find) %>% dplyr::summarise(n = dplyr::n()) %>%
                  dplyr::filter(.data$n > 1) %>% dplyr::pull(.data$find) %>% unique(),
                collapse = "', '")
            )
          )
          test_expect_no_error(
            x <- x %>% split(.$variable),
            info = paste0(red(f), "\tsplitting `exclude_observations` by variable")
          )

          # Check for allowable values of categorical variables
          for (variable in names(x)) {

            find_values <- x[[variable]][["find"]] %>% unique()

            # If the variable to be excluded is a trait:
            if (variable %in% traits$trait_name) {
              test_expect_is_in(
                find_values,
                # Extract values from the data for that variable
                parsed_data %>% dplyr::filter(.data$trait_name == variable) %>% dplyr::pull(.data$value) %>% unique(),
                info = paste0(red(f), "\texclude_observations"), label = sprintf("variable '%s'", variable)
              )

            } else {

            # If the variable to be excluded is `taxon_name`, `location_name` or other metadata fields
              test_expect_is_in(
                find_values, parsed_data %>% dplyr::pull(variable) %>% unique(),
                info = paste0(red(f), "\texclude_observations"), label = sprintf("variable '%s'", variable)
              )
            }
          }
        }

        ## Check config files contain all relevant columns
        # Every `var_in` in `traits` must be in the data: a column of a wide
        # dataset, or a value of a long dataset's trait column. The reverse is not
        # required: a column a wide dataset does not map, or a trait in a long
        # dataset's trait column with no `traits` entry, is left out of the build,
        # so it needs no filtering in `custom_R_code` (#308)
        if (metadata[["dataset"]][["data_is_long_format"]]) {
          trait_column <- metadata[["dataset"]][["trait_name"]]
          test_expect_is_in(
            traits[["var_in"]], unique(data[[trait_column]]),
            info = paste0(red(files[2]), "\ttraits"),
            label = sprintf("`var_in` (values of the trait column `%s`)", trait_column)
          )
        } else {
          test_expect_is_in(
            traits[["var_in"]], names(data),
            info = paste0(red(files[2]), "\ttraits"), label = "`var_in`"
          )
        }


        ## TODO

        ## Make sure specified columns exist


        ## TODO

        ## For numeric trait data, check it looks reasonable & converts properly



        ## Check that not all trait names are NAs
        test_expect_false(
          nrow(traits %>% dplyr::filter(!is.na(.data$trait_name))) == 0,
          info = paste0(red(f), "\ttraits - only contain NA `trait_name`'s"))

        if (nrow(traits %>% dplyr::filter(!is.na(.data$trait_name))) > 0) {

          # Test build dataset
          test_expect_no_error(
            dataset <- test_build_dataset(
              file.path(path_data, dataset_id, "metadata.yml"),
              files[1],
              dataset_id,
              definitions,
              unit_conversions,
              schema,
              resource_metadata,
              taxon_list,
              data = if (custom_code_ran) data,
              custom_R_code = txt
            ),
            info = sprintf("%s\tbuilding dataset", red(dataset_id)))

          ## Check that traits table is not empty
          test_expect_false(nrow(dataset$traits) == 0, info = sprintf("%s\t`traits` table is empty", red(dataset_id)))

          ## Check that dataset can pivot wider
          if (nrow(dataset$traits) > 0) {
            test_expect_true(
              dataset %>% check_pivot_wider(),
              info = sprintf("%s\tduplicate rows detected; `traits` table cannot pivot wider", red(dataset_id))
            )
          }

          ## `collection_date` values must be standard. Checked on the built
          ## table, so it sees what the database will hold -- after
          ## `collection_date_format` is applied, location-level values are
          ## filled in and rows without a trait value are dropped.
          dates <- dataset$traits[["collection_date"]]
          invalid_dates <- unique(dates[util_collection_date_is_valid(dates) %in% FALSE])
          declared_auto <- tryCatch(
            identical(util_check_collection_date_format(metadata[["dataset"]][["collection_date_format"]]), "auto"),
            error = function(e) FALSE
          )
          test_expect_true(
            length(invalid_dates) == 0,
            info = sprintf(
              paste0(
                "%s\t`collection_date` has %d value%s not written as `yyyy-mm-dd`, `yyyy-mm`, `yyyy` or a `/` range of these: '%s'. ",
                "Declare the format they are written in with `collection_date_format` in the `dataset` block of metadata.yml ",
                "(and `collection_date_timezone` for timestamps), or convert them in `custom_R_code`. %s"
              ),
              red(dataset_id), length(invalid_dates), ifelse(length(invalid_dates) == 1, "", "s"),
              paste(utils::head(invalid_dates, 10), collapse = "', '"),
              if (declared_auto && length(invalid_dates) > 0) util_collection_date_auto_message(invalid_dates) else ""
            )
          )

          ## `collection_date` must not be missing -- an unknown date should be
          ## recorded explicitly (e.g. `.na/2009`, which is stored as `2009`),
          ## not left blank. Checked on the built table too, so a date a
          ## location fills in counts, and a row dropped for having no trait
          ## value does not.
          n_missing_dates <- sum(is.na(dates))
          test_expect_true(
            n_missing_dates == 0,
            info = sprintf(
              "%s\tSome date values are NA (%s of %s records)",
              red(dataset_id),
              n_missing_dates,
              length(dates)
            )
          )

          # Test `austraits` functions
          # Testing per study, not on all studies combined (is this ideal?)
          # I'm not testing whether the functions work as intended, just that they throw no error

          test_expect_no_warning(
            dataset_wider <- check_pivot_wider(dataset),
            info = paste0(red(dataset_id), "\t`check_pivot_wider` threw a warning; duplicate rows detected")
          )

          # Commenting out test Dec 2024, because `check_pivot_longer` has been deprecated

          #if (exists("dataset_wider")) {
          #  test_expect_no_warning(
          #    test_expect_no_error(
          #      dataset_longer <- check_pivot_longer(dataset_wider),
          #      info = paste0(red(dataset_id), "\t`check_pivot_longer`")),
          #    info = paste0(red(dataset_id), "\t`check_pivot_longer` threw a warning")
          #  )
          #}
        }

        ## Source id, on the observations the built dataset holds (see above)
        if (exists("dataset", inherits = FALSE) && is.data.frame(dataset[["traits"]])) {
          source_ids <- unique(stats::na.omit(c(
            dataset[["traits"]][["source_id"]], dataset[["excluded_data"]][["source_id"]]
          )))
        }
        check_source_ids(source_ids)
      })
    }
  }


#' Values that `traits$source_id` will hold once a dataset is built
#'
#' Resolves the dataset-level `source_id` in `metadata.yml`, and any trait-level
#' `source_id`, the way `process_parse_data()` does: a value naming a column of
#' the data reads that column; any other value is a constant. An observation left
#' without a value takes the `dataset_id` when built, which always names the
#' dataset's own reference, so is not returned here.
#'
#' @param metadata Metadata list, as read by `yaml::read_yaml()` in `dataset_test()`
#' @param traits The `traits` block of the metadata as a data frame
#' @param data The data, with `custom_R_code` applied
#'
#' @return Character vector of the distinct non-NA values
#' @noRd
dataset_test_source_id_values <- function(metadata, traits, data) {

  resolve <- function(v) {
    v <- as.character(v)
    v <- v[!is.na(v)]
    unlist(lapply(v, function(x) {
      if (!is.null(data[[x]])) as.character(data[[x]]) else x
    }))
  }

  values <- resolve(metadata[["dataset"]][["source_id"]])

  if (is.data.frame(traits) && "source_id" %in% names(traits)) {
    values <- c(values, resolve(traits[["source_id"]]))
  }

  unique(values[!is.na(values)])
}
