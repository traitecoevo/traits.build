#' Path to the `metadata.yml` file for specified `dataset_id`
#'
#' @param dataset_id Identifier for a particular study in the database
#' @param path_data Path to folder with data
#'
#' @return A string
metadata_path_dataset_id <- function(dataset_id, path_data = "data") {
  file.path(path_data, dataset_id, "metadata.yml")
}

#' Create a template of file `metadata.yml` for specified `dataset_id`
#'
#' Includes place-holders for major sections of the metadata.
#'
#' @inheritParams metadata_path_dataset_id
#' @param path Location of file where output is saved
#' @param skip_manual Allows skipping of manual selection of variables, default = FALSE
#' @param user_responses Named list containing simulated user input for manual selection
#' of variables, mainly for testing purposes
#'
#' @importFrom readr read_csv
#' @importFrom utils menu
#' @return A yaml file template for metadata
#' @export
metadata_create_template <- function(dataset_id,
                                     path = file.path("data", dataset_id),
                                     skip_manual = FALSE,
                                     user_responses = NULL
                                     ) {

  if (file.exists(paste0(path, "/metadata.yml"))) {
    message(
      sprintf(
        red("Metadata for ") %+%
          blue("%s") %+% red(" already exists and will be overwritten"),
        blue(dataset_id)
      ))
  }

  `%notin%` <- Negate(`%in%`)
  fields <- c("source", "contributors", "dataset")
  articles <- c("key", "bibtype", "year", "author", "title", "journal", "volume", "number", "pages", "doi")

  # Get schema and build metadata template
  out <- get_schema()$metadata$elements

  out[names(out) %notin% fields] <- NA
  out$source <- out$source$values["dataset"]
  out$source$dataset <- out$source$dataset$values[articles]
  out$source$dataset[] <- "unknown"
  out$source$dataset["key"] <- dataset_id
  out$source$dataset["bibtype"] <- "Article"

  collectors <- c("last_name", "given_name", "ORCID", "affiliation")

  out$contributors <- out$contributors$elements
  out$contributors$data_collectors <- list(out$contributors$data_collectors$elements[collectors])
  out$contributors$data_collectors[[1]][] <- "unknown"
  out$contributors[c("assistants", "dataset_curators")] <- "unknown"

  out$dataset <-
    out$dataset$values[c("data_is_long_format", "custom_R_code", "collection_date", "taxon_name", "location_name",
                         "description", "basis_of_record", "life_stage", "sampling_strategy", "original_file", "notes")]
  out$dataset[] <- "unknown"
  out$dataset$custom_R_code <- NA

  if (skip_manual == FALSE) {

    # Fill metadata fields with manual selection from user
    if (is.null(user_responses)) {

      # Check format of data
      tmp <- menu(c("Long", "Wide"), title = "Is the data long or wide format?")
      data_is_long_format <- ifelse(tmp == 1, TRUE, FALSE)

      out$dataset$data_is_long_format <- data_is_long_format

      data <- util_read_data(dataset_data_file(path))

      # Setup config and select columns as appropriate
      if (data_is_long_format) {
        v1 <- c("taxon_name", "trait_name", "value")
      } else {
        out$dataset[c("trait_name", "value")] <- NULL
        v1 <- c("taxon_name")
      }

      for (v in v1) {
        out[["dataset"]][[v]] <- metadata_user_select_column(v, names(data))
      }

      v2 <- c("location_name", "individual_id", "collection_date")

      for (v in v2) {
        tmp <- metadata_user_select_column(v, c(NA, names(data)))
        if (!is.na(tmp)) {
          out[["dataset"]][[v]] <- tmp
        }
        if (v == "collection_date" && is.na(tmp)) {
          collection_date <- readline(prompt = "\nEnter `collection_date` range in format '2007/2009': ")
          out[["dataset"]][[v]] <- collection_date
        }
      }

      # `repeat_measurements_id`
      tmp <- menu(c("Yes", "No"), title = "\nDo all traits need `repeat_measurements_id`'s?")

      if (tmp == 1) {
        repeat_measurements_id <- TRUE
        out[["dataset"]][["repeat_measurements_id"]] <- repeat_measurements_id
      }

    # Use `user_responses` to fill metadata fields
    } else {

      data_is_long_format <- user_responses$data_is_long_format
      out$dataset$data_is_long_format <- data_is_long_format

      data <- util_read_data(dataset_data_file(path))

      # Setup config and select columns as appropriate
      if (data_is_long_format) {
        v1 <- c("taxon_name", "trait_name", "value")
      } else {
        out$dataset[c("trait_name", "value")] <- NULL
        v1 <- c("taxon_name")
      }

      for (v in v1) {
        out[["dataset"]][[v]] <- user_responses[[v]]
      }

      v2 <- c("location_name", "individual_id", "collection_date")

      for (v in v2) {
        tmp <- user_responses[[v]]
        if (!is.na(tmp)) {
          out[["dataset"]][[v]] <- tmp
        }
      }

      # `repeat_measurements_id`
      if (!is.null(user_responses[["repeat_measurements_id"]]) && user_responses[["repeat_measurements_id"]] == TRUE) {
        out[["dataset"]][["repeat_measurements_id"]] <- TRUE
      }

    }
  }

  # Reorder elements in dataset
  order <- c("data_is_long_format", "custom_R_code", "collection_date", "taxon_name", "trait_name",
             "value", "location_name", "individual_id", "repeat_measurements_id", "description",
             "basis_of_record", "life_stage", "sampling_strategy", "original_file", "notes")

  order <- order[which(order %in% names(out[["dataset"]]))]
  out[["dataset"]] <- out[["dataset"]][order]

  write_metadata(out, paste0(path, "/metadata.yml"))
  return(invisible(out))

}


#' Select column by user
#'
#' `metadata_user_select_column` is used to select which columns in a dataframe/tibble
#' corresponds to the variable of interest. It is used to compile the metadata yaml
#' file by prompting the user to choose the relevant columns. It is used in
#' `metadata_add_locations` and `metadata_create_template`.
#'
#' @param column Name of the variable of interest
#' @param choices The options that can be selected from
#'
metadata_user_select_column <- function(column, choices) {

  tmp <- utils::menu(choices, title = sprintf("\nSelect column for `%s`", column))

  choices[tmp]
}


#' Select variable names by user
#'
#' `metadata_user_select_names` is used to prompt the user to select the variables that
#' are relevant for compiling the metadata yaml file. It is currently used for
#' `metadata_add_traits`, `metadata_add_locations` and `metadata_add_contexts`.
#'
#' @param title Character string providing the instruction for the user
#' @param vars Variable names
#'
metadata_user_select_names <- function(title, vars) {

  txt <- sprintf(
    "%s (by number separated by space; e.g. '1 2 4'):\n%s\n",
    title, paste(sprintf("%d: %s", seq_len(length(vars)), vars), collapse = "\n")
  )

  success <- FALSE
  while (!success) {
    cat(txt)
    i <- readline("\nSelection: ")
    i <- strsplit(i, " ")[[1]] %>% as.integer()

    if (all(i %in% seq_len(length(vars)))) {
      success <- TRUE
    } else {
      message("Invalid selection, please try again\n")
    }
  }

  vars[i]

}


#' Check the output of running `custom_R_code` specified in
#' the metadata for specified `dataset_id`
#'
#' Function to check the output of running `custom_R_code` specified in
#' the `metadata.yml` file for specified `dataset_id`.
#' For the specified `dataset_id`, reads in the file `data.csv` and
#' applies manipulations as described in the file `metadata.yml`
#'
#' @inheritParams metadata_path_dataset_id
#'
#' @export
metadata_check_custom_R_code <- function(dataset_id, path_data = "data") {

  # Read metadata
  metadata <- read_metadata_dataset(dataset_id, path_data)

  # Load trait data and run `custom_R_code`
  util_read_data(dataset_data_file(file.path(path_data, dataset_id))) %>%
    process_custom_code(metadata[["dataset"]][["custom_R_code"]])()

}


#' For specified `dataset_id`, populate columns for traits into metadata
#'
#' This function asks users which traits they would like to keep, and adds a template
#' for those traits in the metadata. This template must then be finished manually.
#'
#' Can also be used to add a trait to an existing metadata file.
#'
#' @inheritParams metadata_path_dataset_id
#' @param user_responses Named list containing simulated user input for manual selection
#' of variables, mainly for testing purposes
#'
#' @importFrom rlang .data
#' @importFrom crayon %+%
#' @export
metadata_add_traits <- function(dataset_id, user_responses = NULL) {

  # Read metadata
  metadata <- read_metadata_dataset(dataset_id)

  # Load and clean trait data
  data <- util_read_data(dataset_data_file(file.path("data", dataset_id))) %>%
    process_custom_code(metadata[["dataset"]][["custom_R_code"]])()

  # Get list of potential traits
  if (!metadata$dataset$data_is_long_format) {
    v <- names(data)
  } else {
    v <- unique(data[[metadata$dataset$trait_name]])
  }

  # Check if `user_responses` have been inputted
  if (is.null(user_responses)) {
    var_in <-
      metadata_user_select_names(
        paste("Indicate all columns you wish to keep as distinct traits in", dataset_id), v
      )
  } else {
    var_in <- user_responses$var_in
  }

  traits <- tibble::tibble(
    var_in = var_in,
    unit_in = "unknown",
    trait_name = "unknown",
    entity_type = "unknown",
    value_type = "unknown",
    basis_of_value = "unknown",
    replicates = "unknown",
    methods = "unknown")

  # Check if existing content, if so append
  if (!all(is.na(metadata$traits))) {

    existing_var_in <- metadata$traits %>% util_traits_to_df() %>% dplyr::pull("var_in")
    if (any(var_in %in% existing_var_in)) {
      message(
        sprintf(red("Following traits already exist in the metadata and will be skipped: ") %+%
          green("'%s'"),
        paste(var_in[var_in %in% existing_var_in], collapse = "', '"))
      )
    }

    # Append new traits if not already in metadata
    traits <- dplyr::bind_rows(metadata$traits %>% util_traits_to_df(), traits) %>%
      dplyr::filter(!duplicated(var_in))

    if (length(var_in[!var_in %in% existing_var_in]) > 0) {
      message(
        sprintf(
          red("Following traits added to metadata for %s") %+% red(": ") %+% green("'%s'") %+% red("\n\tPlease complete information in %s"),
          blue(dataset_id),
          paste(var_in[!var_in %in% existing_var_in], collapse = "', '"),
          blue(dataset_id %>% metadata_path_dataset_id())
        ))
    }
  } else {
    message(
      sprintf(
        red("Following traits added to metadata for %s") %+% red(": ") %+% green("'%s'") %+% red("\n\tPlease complete information in %s"),
        blue(dataset_id),
        paste(var_in, collapse = "', '"),
        blue(dataset_id %>% metadata_path_dataset_id())
      ))
  }

  new_traits <- traits %>% traits.use::convert_df_to_list()

  # `omit_values` does not survive the round trip through a table above, so
  # carry it across from the existing entry each row was made from: the first
  # with its `var_in`, as the table keeps only that one
  if (is.list(metadata$traits)) {
    entry_var_in <- vapply(
      metadata$traits, function(x) as.character(x[["var_in"]])[1], character(1)
    )
    for (j in seq_along(new_traits)) {
      i <- match(new_traits[[j]][["var_in"]], entry_var_in)
      if (!is.na(i) && !is.null(metadata$traits[[i]][["omit_values"]])) {
        new_traits[[j]][["omit_values"]] <- metadata$traits[[i]][["omit_values"]]
      }
    }
  }

  metadata$traits <- new_traits
  write_metadata_dataset(metadata, dataset_id)
  return(invisible(metadata))

}


#' For specified `dataset_id` import location data from a dataframe
#'
#' This functions asks users which columns in the dataframe they would like to keep
#' and records this appropriately in the metadata. The input data is assumed to be
#' in wide format.
#' The output may require additional manual editing.
#'
#' @inheritParams metadata_path_dataset_id
#' @param location_data A dataframe of site variables
#' @param user_responses Named list containing simulated user input for manual selection
#' of variables, mainly for testing purposes
#' @param file Name of a csv file to hold the locations, written beside
#'  `metadata.yml` and referred to from it as `locations: <file>`, instead of
#'  listing every location in the yaml. Worth using for a dataset with many
#'  locations, such as one generating a location per georeferenced record.
#'
#' @importFrom rlang .data
#' @export
#' @examples
#' \dontrun{
#' austraits$locations %>% dplyr::filter(dataset_id == "Falster_2005_1") %>%
#' select(-dataset_id) %>% spread(location_property, value) %>% type_convert() -> location_data
#' metadata_add_locations("Falster_2005_1", location_data)
#' metadata_add_locations("AVH_2026", location_data, file = "locations.csv")
#' }
metadata_add_locations <- function(dataset_id, location_data, user_responses = NULL,
                                   file = NULL) {

  vars <- names(location_data)

  # Read metadata
  metadata <- read_metadata_dataset(dataset_id)

  if (!all(is.na(metadata[["locations"]]))) {
    message(sprintf(red("Location metadata for %s") %+% red(" already exists and will be overwritten"), blue(dataset_id)))
  }

  # Check if `user_responses` have been inputted
  if (is.null(user_responses)) {
    # Choose column for location_name
    location_name <- metadata_user_select_column("location_name", vars)

    # From remaining variables, choose those to keep
    keep <- metadata_user_select_names(
      paste("Indicate all columns you wish to keep as distinct location_properties in",
      dataset_id), vars[vars != location_name]
    )
  } else {
    location_name <- user_responses$location_name
    keep <- user_responses$keep
  }

  # Save and notify
  location_data <-  location_data %>%
    dplyr::select(dplyr::all_of(c(location_name, keep))) %>%
    dplyr::distinct()

  # If user didn't select any variables to keep, so add defaults
  if (is.na(keep[1])) {
    location_data <-  location_data %>%
    dplyr::mutate(
      `latitude (deg)` = NA_character_,
      `longitude (deg)` = NA_character_,
      `description` = NA_character_,
      )
  }

  location_names <- unique(location_data[[location_name]])

  if (is.null(file)) {

    metadata$locations <- location_data %>%
      dplyr::select(-dplyr::any_of(location_name)) %>%
      split(location_data[[location_name]]) %>%
      lapply(as.list)

    # A location per georeferenced record makes a `metadata.yml` unreadable --
    # `AVH_2026` in austraits.build reaches 487,518 lines (#263)
    if (length(location_names) >= locations_file_suggest_at) {
      message(
        sprintf(
          red("%s locations is a lot to hold in `metadata.yml`. ") %+%
            red("Consider `metadata_add_locations(..., file = \"%s\")`, ") %+%
            red("which keeps them in a csv file beside it instead."),
          blue(length(location_names)), blue(locations_file_default)
        )
      )
    }

  } else {

    metadata$locations <- location_data %>%
      dplyr::rename(dplyr::all_of(c("location_name" = location_name)))
    attr(metadata$locations, "locations_file") <- file
  }

  message(
    sprintf(
      red("Following locations added to metadata for %s") %+% red(": ") %+% green("'%s'\n\t") %+%
        red("with variables ") %+% green("'%s'\n\t") %+% red("Please complete information in %s"),
      blue(dataset_id),
      paste(location_names, collapse = "', '"),
      ifelse(is.na(keep[1]), "latitude (deg)', 'longitude (deg)', 'description", paste(keep, collapse = "', '")),
      blue(dataset_id %>% metadata_path_dataset_id())
    )
  )

  if (nrow(location_data) != length(unique(location_data[[location_name]]))) {
  message(
    sprintf(
      red("WARNING: The number of unique location names (%s), is less than the number rows of location data to add (%s). ") %+%
        red("Manual editing is REQUIRED in %s to ensure each location has a single value for each location property."),
      blue(length(unique(location_data[[location_name]]))),
      blue(nrow(location_data)),
      blue(dataset_id %>% metadata_path_dataset_id())
    )
  )
  }

  write_metadata_dataset(metadata, dataset_id)
  return(invisible(metadata))

}


#' For specified `dataset_id` import context data from a dataframe
#'
#' This functions asks users which columns in the dataframe they would like to keep
#' and records this appropriately in the metadata. The input data is assumed to be
#' in wide format.
#' The output may require additional manual editing.
#'
#' @inheritParams metadata_path_dataset_id
#' @param overwrite Overwrite existing information
#' @param user_responses Named list containing simulated user input for manual selection
#' of variables, mainly for testing purposes
#'
#' @importFrom rlang .data
#' @export
metadata_add_contexts <- function(dataset_id, overwrite = FALSE, user_responses = NULL) {

  # Read metadata
  metadata <- read_metadata_dataset(dataset_id)

  # Load and clean trait data
  data <-
    util_read_data(dataset_data_file(file.path("data", dataset_id))) %>%
    process_custom_code(metadata[["dataset"]][["custom_R_code"]])()

  # `read_csv` parses time-like columns as `hms`, which reformats the text in
  # data.csv ("9:00" is read as "09:00:00"). Record the reformatted strings,
  # since those are what the build and `dataset_test` compare against, and warn
  # the user so the values written here don't look inconsistent with data.csv.
  time_cols <- names(data)[purrr::map_lgl(data, ~ inherits(.x, "hms"))]

  if (length(time_cols) > 0) {
    data <- data %>%
      dplyr::mutate(dplyr::across(dplyr::all_of(time_cols), as.character))

    message(
      sprintf(
        red("Time data detected in column(s) ") %+% green("'%s'") %+%
          red("\n\tValues are reformatted to 'hh:mm:ss' to match how the build reads them"),
        paste(time_cols, collapse = "', '")
      )
    )
  }

  # Get list of potential columns
  v <- names(data)

  contexts <- list()
  n_existing <- 0

  # Check for existing info
  if (!overwrite && !is.na(metadata$contexts[1])) {
    contexts <- metadata$contexts
    n_existing <- length(metadata$contexts)

    message(
      sprintf(
        red("Existing context information detected, from the following columns in the dataset: ") %+%
        green("'%s'\n\t") %+% red("Metadata is being appended; please review duplicates manually"),
      contexts %>% purrr::map_chr(~.x[["var_in"]]) %>% paste(collapse = "', '"))
    )
  }

  # Populate context metadata with manual selection from user
  if (is.null(user_responses)) {

    var_in <- metadata_user_select_names(
      paste("Indicate all columns that contain additional contextual data for ", dataset_id), v)
    categories <-
      c("treatment_context", "plot_context", "temporal_context",
        "method_context", "entity_context")

    for (i in seq_along(var_in)) {

      ii <- n_existing + i
      category <- metadata_user_select_names(
        paste("What category does context", var_in[i], "fit in?"), categories)
      context_values <- data[[var_in[i]]] %>% unique() %>% na.omit() %>% as.character()

      message(sprintf("\tThe following values exist for this context: %s", context_values %>% paste(collapse = ", ")))

      replace_needed <- readline(prompt = "Are replacement values required? (y/n) ")

      description_needed <- readline(prompt = "Are descriptions required? (y/n) ")

      contexts[[ii]] <-
        list(
          context_property = "unknown",
          category = category,
          var_in = var_in[i],
          values = tibble::tibble(
            find = context_values,
            value = context_values,
            description = "unknown"
          )
        )

      if (tolower(replace_needed) == "y") {
        contexts[[ii]][["values"]][["value"]] <- "unknown"
      } else {
        contexts[[ii]][["values"]][["find"]] <- NULL
      }

      # Don't list the description field if no descriptions are required
      if (tolower(description_needed) == "y") {
        contexts[[ii]][["values"]][["description"]] <- "unknown"
      } else {
        contexts[[ii]][["values"]][["description"]] <- NULL
      }
    # If neither replacement values nor descriptions are required,
    # there is no reason to list the values; these will be automatically read in later
      if (tolower(replace_needed) == "n" && tolower(description_needed) == "n") {
        contexts[[ii]][["values"]] <- NULL
      }
    }

  # Populate context metadata with `user_responses`
  } else {

    var_in <- user_responses$var_in
    categories <- user_responses$categories
    replace_needed <- user_responses$replace_needed

    for (i in seq_along(var_in)) {

      ii <- n_existing + i
      category <- categories[i]
      context_values <- data[[var_in[i]]] %>% unique() %>% na.omit() %>% as.character()

      contexts[[ii]] <-
        list(
          context_property = "unknown",
          category = category,
          var_in = var_in[i],
          values = tibble::tibble(
            find = context_values,
            value = context_values,
            description = "unknown"
          )
        )

      if (tolower(replace_needed[i]) == "y") {
        contexts[[ii]][["values"]][["value"]] <- "unknown"
      } else {
        contexts[[ii]][["values"]][["find"]] <- NULL
      }
    }
  }

  metadata$contexts <- contexts
  write_metadata_dataset(metadata, dataset_id)
  return(invisible(metadata))

}

#' For specified `dataset_id` import database cross-referencing identifer data from a dataframe
#'
#' This functions asks users which columns in the dataframe they would like to keep
#' and records this appropriately in the metadata. The input data is assumed to be
#' in wide format.
#' The output may require additional manual editing if the user selects a non-standard identifier type.
#'
#' @inheritParams metadata_path_dataset_id
#' @param overwrite Overwrite existing information
#' @param user_responses Named list containing simulated user input, so the
#' function can be driven without an interactive prompt. Expects `var_in`, a
#' vector of column names, and `identifier_type`, one type per column.
#'
#' @return Invisibly, the updated metadata list. Called for the side effect of
#' writing `metadata.yml` for `dataset_id`.
#'
#' @importFrom rlang .data
#' @export
metadata_add_identifiers <- function(dataset_id, overwrite = FALSE,
                                     user_responses = NULL) {

  # Read metadata
  metadata <- read_metadata_dataset(dataset_id)

  # Load and clean trait data
  data <-
    util_read_data(dataset_data_file(file.path("data", dataset_id))) %>%
    process_custom_code(metadata[["dataset"]][["custom_R_code"]])()

  # Get list of potential columns
  v <- names(data)

  # Check for existing info and if it exists, retain information if overwrite = FALSE
  #
  # `metadata$identifiers` is NULL when the key is absent, which is the case for
  # every dataset the first time this is called. `is.na(NULL[1])` is
  # `logical(0)`, so the previous guard reduced to `if (NA)` and failed with
  # "missing value where TRUE/FALSE needed". Matching the test used in
  # `dataset_process()` short-circuits correctly, since `all(is.na(NULL))` is
  # TRUE.
  has_existing <-
    "identifiers" %in% names(metadata) &&
    !all(is.na(metadata[["identifiers"]]))

  if (!overwrite && has_existing) {

    identifiers <- metadata$identifiers
    n_existing <- length(metadata$identifiers)

    message(
      sprintf(
        red("Existing identifier information detected, from the following columns in the dataset: ") %+%
        green("'%s'\n\t") %+% red("Metadata is being appended; please review duplicates manually"),
      identifiers %>% purrr::map_chr(~.x[["var_in"]]) %>% paste(collapse = "', '"))
    )

  } else {

    identifiers <- list()
    n_existing <- 0

  }

    types <-
      c("catalogNumber", "collectionID", "institutionCode", "institutionID", "materialSampleID", "occurrenceID")

    if (!is.null(user_responses)) {
      var_in <- user_responses[["var_in"]]
      identifier_types <- user_responses[["identifier_type"]]

      if (length(identifier_types) != length(var_in)) {
        stop("`user_responses` needs one `identifier_type` per `var_in` column")
      }
    } else {
      var_in <- metadata_user_select_names(
        paste("Indicate all columns that contain identifiers that cross-reference between observations in ", dataset_id, " and an herbarium voucher or another database."), v)

      identifier_types <- purrr::map_chr(
        var_in,
        ~ metadata_user_select_names(
          paste("What identifier type does ", .x, "fit in?"), types)
      )
    }

    for (i in seq_along(var_in)) {

      ii <- n_existing + i

      identifiers[[ii]] <-
        list(
          var_in = var_in[i],
          identifier_type = identifier_types[i],
          # `institution_code` is not asked for, since it cannot be inferred
          # from the data; the user fills it in afterwards. This was written as
          # a bare `.na`, which is YAML's null but not an R object, so the
          # function errored with "object '.na' not found" the moment a column
          # was selected -- i.e. it never worked at all.
          institution_code = NA_character_
        )

    }

  metadata$identifiers <- identifiers
  write_metadata_dataset(metadata, dataset_id)
  return(invisible(metadata))

}

#' Adds citation details to a metadata file for given study
#'
#' A dataset's `dataset` reference (the dataset itself) is a single entry,
#' which this overwrites, keyed by the `dataset_id`. Its `source` references
#' (for a compilation, the studies observations were taken from, each named in the
#' data's `source_id`) and `secondary` references (later publications re-using
#' the same data) are lists: the reference is appended, or replaces the listed
#' entry that already has its `key`, in `metadata.yml` or in the file the list
#' is kept in. See `util_flatten_sources()` for the shape of the block.
#'
#' @inheritParams metadata_path_dataset_id
#' @param file Name of file where reference is saved
#' @param type Type of reference: `dataset`, `source` or `secondary`
#' @param drop Variables in bibtex to ignore
#'
#' @return `metadata.yml` file with citation details added
#' @export
#'
metadata_add_source_bibtex <- function(dataset_id, file,
                                       type = "dataset",
                                       drop = c("dateobj", "month")) {

  types <- c("dataset", "source", "secondary")
  if (length(type) != 1 || !type %in% types) {
    stop(sprintf(
      "`type` must be one of %s (`primary` is now `dataset`, and `original_source` is now `source`). References of one type are listed together under that key, so numbered types such as `secondary_02` are no longer used.",
      paste(sprintf("'%s'", types), collapse = ", ")), call. = FALSE)
  }

  # Read in file, convert to list
  bib <- RefManageR::ReadBib(file) %>% util_bib_to_list()

  for (v in drop)
    bib[[v]] <- NULL

  if (!is.null(bib$url) && !is.null(bib$doi))
    bib[["url"]] <- NULL

  if (tolower(bib$bibtype) == "article")
    bib[["publisher"]] <- NULL

  # Standardise author names capitalisation
  bib[["author"]] <-
    strsplit(bib[["author"]], split = " ") %>%
    purrr::map(
      ~ifelse(
        # If the word is 'and', make lowercase, otherwise make every word title case
        .x != "and",
        stringr::str_to_title(.x),
        stringr::str_to_lower(.x)
    )) %>% unlist %>% paste(collapse = " ")

  # The dataset's own reference is keyed by its `dataset_id`, exactly: each
  # observation's `source_id` defaults to it. (Standardising it as below once turned
  # `Smith_2020_2` into `Smith_2020` and `McQuillan_2020` into `Mcquillan_2020`.)
  # Other keys get standard capitalisation
  if (type == "dataset") {
    bib[["key"]] <- dataset_id
  } else {
    bib[["key"]] <- stringr::word(bib[["key"]], 1L, sep = "_") %>%
      stringr::str_to_title() %>%
      paste(stringr::word(bib[["key"]], 2, sep = "_"), sep = "_")
  }

  # Somewhat sensible ordering of elements
  order <- c("key", "bibtype", "year", "author", "journal", "title", "volume", "number",
              "pages", "doi", "publisher", "place")
  v <-  c(order, names(bib)) %>% unique()
  v <- v[v %in% names(bib)]

  metadata <- read_metadata_dataset(dataset_id)
  # Stops, naming the entry to convert, if the file is still in the old shape
  util_flatten_sources(metadata[["source"]])

  if (type == "dataset") {
    # Output message if source metadata already exists
    if (any(metadata[["source"]][["dataset"]][c("year", "author", "journal", "title", "volume", "doi")] != "unknown")) {
      message(sprintf(red("Dataset source metadata for %s ") %+% red("already exists and is being overwritten"), blue(dataset_id)))
    }
    metadata$source$dataset <- bib[v]
  } else {
    # Append to the list, or replace the entry already carrying this key
    existing <- metadata[["source"]][[type]]
    # A list kept in its own file is written back there
    sources_file <- attr(existing, "sources_file")
    # No entry yet, or `secondary: .na`: start the list
    if (!is.list(existing)) existing <- list()
    existing_keys <- vapply(existing, function(e) {
      if (is.null(e[["key"]])) NA_character_ else as.character(e[["key"]])
    }, character(1))
    i <- which(existing_keys == bib$key)
    if (length(i) > 0) {
      message(sprintf(red("Source metadata of type ") %+% green("'%s'") %+% red(" for %s") %+% red(" already exists and is being overwritten"), type, blue(bib$key)))
      existing[[i[1]]] <- bib[v]
    } else {
      existing <- c(existing, list(bib[v]))
    }
    attr(existing, "sources_file") <- sources_file
    metadata$source[[type]] <- existing
  }

  write_metadata_dataset(metadata, dataset_id)

}


#' Standardise doi
#'
#' @param doi doi of reference to add
util_standardise_doi <- function(doi) {

  if (stringr::str_starts(doi, "https://doi.org/"))
    return(gsub("https://doi.org/", "", doi, fixed = TRUE))

  if (stringr::str_starts(doi, "http://doi.org/"))
    return(gsub("http://doi.org/", "", doi, fixed = TRUE))

  if (stringr::str_starts(doi, "doi.org/"))
    return(gsub("doi.org/", "", doi, fixed = TRUE))

  return(doi)

}


#' Adds citation details from a doi to a metadata file for a `dataset_id`
#'
#' Uses rcrossref package to access publication details from the crossref
#' database. `rcrossref` is an optional dependency; it is only needed when
#' `bib` is not supplied, and can be installed with
#' `install.packages("rcrossref")`.
#'
#' @param bib (Only use for testing purposes) Result of calling `bib rcrossref::cr_cn(doi)`
#' @inheritParams metadata_path_dataset_id
#' @inheritParams util_standardise_doi
#' @param ... Arguments passed from metadata_add_source_bibtex()
#'
#' @return `metadata.yml` file with citation details added
#' @export
#'
metadata_add_source_doi <- function(..., doi, bib = NULL) {

  doi <- util_standardise_doi(doi)

  if (is.null(bib)) {
    util_require_package("rcrossref", "to look up citation details for a doi.")
    bib <- rcrossref::cr_cn(doi)
  }

  if (is.null(bib)) {
    message(red("DOI not available in Crossref database, please fill record manually"))
    return(invisible())
  }

  file <- tempfile()
  writeLines(bib, file)

  metadata_add_source_bibtex(file = file, ...)

}


#' Convert the `source:` blocks of `metadata.yml` files to the current shape
#'
#' Earlier versions of traits.build wrote a dataset's own reference as
#' `primary`, the studies a compilation's observations were taken from as
#' `original_source` or `original`, and each further reference as its own
#' numbered entry (`secondary_01`, `original_01`, ...). traits.build now reads
#' a single `dataset` reference and two lists, `source` and `secondary`, one
#' `- key:` item per reference (see [util_flatten_sources()]), and stops on a
#' file in an older shape. This converts every shape earlier versions wrote.
#'
#' The files are edited as text, so nothing outside the `source:` block
#' changes and every line of every reference is kept byte for byte: only the
#' entry headings are renamed and moved. Each converted file is checked: it
#' must hold exactly the references it did, of the same types in the same
#' order, and read without error.
#'
#' Some things need a person rather than a script, and are reported but not
#' changed: a `dataset` reference whose `key` is not the `dataset_id`, and
#' `source_id` values that name neither the `dataset_id` nor a `source`
#' reference. Run [dataset_test()] after converting to see these in full.
#'
#' @param dataset_ids Datasets to convert; by default every dataset in
#'   `path_data`
#' @param path_data Folder holding the datasets
#'
#' @return Invisibly, a tibble with one row per dataset: `dataset_id`,
#'   `converted` (whether its `metadata.yml` was rewritten) and `issues` (what
#'   needs a person, or `NA`)
#' @export
#' @examples
#' \dontrun{
#' # From the root of a database repository
#' result <- metadata_convert_sources()
#' result[!is.na(result$issues), ]
#' }
metadata_convert_sources <- function(dataset_ids = NULL, path_data = "data") {

  if (is.null(dataset_ids)) {
    dataset_ids <- sort(basename(dirname(
      Sys.glob(file.path(path_data, "*", "metadata.yml"))
    )))
  }

  result <- purrr::map_dfr(dataset_ids, function(dataset_id) {
    path <- file.path(path_data, dataset_id, "metadata.yml")
    converted <- util_convert_sources_file(path)
    issues <- util_check_converted_sources(dataset_id, path_data)
    tibble::tibble(
      dataset_id = dataset_id,
      converted = converted,
      issues = if (length(issues) > 0) paste(issues, collapse = "; ") else NA_character_
    )
  })

  message(sprintf(
    "%s of %s datasets converted; %s with issues to resolve by hand",
    sum(result$converted), nrow(result), sum(!is.na(result$issues))
  ))

  invisible(result)
}


#' Convert the `source:` block of one `metadata.yml` file
#'
#' @param path Location of the metadata file
#'
#' @return `TRUE` if the file was rewritten
#' @noRd
util_convert_sources_file <- function(path) {

  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  new <- util_convert_source_block(lines, path)

  if (identical(new, lines)) return(FALSE)

  # The references, by type, before and after: identical, or nothing is written
  references <- function(lines) {
    source <- yaml::read_yaml(text = paste(lines, collapse = "\n"))[["source"]]
    flat <- util_flatten_sources(util_read_sources_files(source, path), strict = FALSE)
    split(flat$entry, flat$type)
  }
  before <- references(lines)
  after <- references(new)
  for (type in union(names(before), names(after))) {
    if (!identical(before[[type]], after[[type]])) {
      stop(sprintf("%s: `%s` references differ after conversion; file left unchanged", path, type),
           call. = FALSE)
    }
  }
  # Strict read: the result is what the build accepts
  util_flatten_sources(
    util_read_sources_files(yaml::read_yaml(text = paste(new, collapse = "\n"))[["source"]], path)
  )

  writeLines(new, path, useBytes = TRUE)
  TRUE
}


#' Rewrite the lines of a `source:` block in the current shape
#'
#' @param lines Lines of a `metadata.yml` file
#' @param path Location of the file, for messages
#'
#' @return The lines, with the `source:` block converted
#' @noRd
util_convert_source_block <- function(lines, path) {

  start <- grep("^source:\\s*$", lines)
  if (length(start) != 1) {
    stop(sprintf("%s: expected one `source:` line, found %d", path, length(start)), call. = FALSE)
  }
  later <- which(grepl("^[^[:space:]#]", lines) & seq_along(lines) > start)
  end <- if (length(later)) min(later) - 1 else length(lines)
  if (end <= start) return(lines)
  block <- lines[(start + 1):end]

  # Each entry is a heading at two spaces (`  primary:`, `  secondary_01:`, or
  # `  secondary: .na` with its value inline) and the lines below it
  heading_i <- grep("^  [A-Za-z_0-9]+:", block)
  if (length(heading_i) == 0) return(lines)
  prefix <- block[seq_len(heading_i[1] - 1)]
  slots <- sub("^  ([A-Za-z_0-9]+):.*$", "\\1", block[heading_i])
  inline <- trimws(sub("^  [A-Za-z_0-9]+:", "", block[heading_i]))
  entry_end <- c(heading_i[-1] - 1, length(block))
  entries <- Map(function(s, e) block[s:e], heading_i, entry_end)
  types <- util_source_type_current(slots)
  is_list <- vapply(entries, function(e) length(e) > 1 && grepl("^  - ", e[2]), logical(1))

  out <- prefix
  for (type in c("dataset", "source", "secondary", setdiff(unique(types), c("dataset", "source", "secondary")))) {

    idx <- which(types == type)
    if (length(idx) == 0) next

    if (!type %in% c("dataset", "source", "secondary")) {
      # Not a type of reference: left as it is, for `dataset_test()` to report
      for (k in idx) out <- c(out, entries[[k]])
      next
    }

    if (type == "dataset") {
      if (length(idx) > 1) {
        stop(sprintf("%s: more than one dataset reference (`%s`)", path, paste(slots[idx], collapse = "`, `")),
             call. = FALSE)
      }
      out <- c(out, sub("^  [A-Za-z_0-9]+:", "  dataset:", entries[[idx]][1]), entries[[idx]][-1])
      next
    }

    # A list: gather every entry of this type under one heading, in order
    has_body <- idx[lengths(entries[idx]) > 1]
    files <- inline[idx][vapply(inline[idx], util_sources_is_file, logical(1), USE.NAMES = FALSE)]
    if (length(files) > 0) {
      if (length(has_body) > 0 || length(files) > 1) {
        stop(sprintf("%s: `%s` names a file and also lists references", path, type), call. = FALSE)
      }
      out <- c(out, sprintf("  %s: %s", type, files))
      next
    }
    if (length(has_body) == 0) {
      # Only `secondary: .na` or the like: keep it as it was written
      out <- c(out, sprintf("  %s: %s", type, inline[idx[1]]))
      next
    }
    out <- c(out, sprintf("  %s:", type))
    for (k in has_body) {
      body <- entries[[k]][-1]
      if (!is_list[k]) {
        # One reference as a mapping: its first field becomes the list item
        if (!grepl("^    key:", body[1])) {
          stop(sprintf("%s: entry `%s`: first field is not `key`", path, slots[k]), call. = FALSE)
        }
        body[1] <- sub("^    ", "  - ", body[1])
      }
      out <- c(out, body)
    }
  }

  c(lines[seq_len(start)], out, if (end < length(lines)) lines[(end + 1):length(lines)])
}


#' What a converted `source:` block still needs from a person
#'
#' @param dataset_id Identifier for a particular study in the database
#' @param path_data Folder holding the datasets
#'
#' @return Character vector of issues, empty if none
#' @noRd
util_check_converted_sources <- function(dataset_id, path_data) {

  issues <- character()
  path <- file.path(path_data, dataset_id, "metadata.yml")

  tryCatch({
    metadata <- yaml::read_yaml(path)
    flat <- util_flatten_sources(
      util_read_sources_files(metadata[["source"]], path), strict = FALSE)

    dataset_key <- flat$key[flat$type == "dataset"]
    if (length(dataset_key) == 1 && !identical(dataset_key, dataset_id)) {
      issues <- c(issues, sprintf(
        "dataset reference key `%s` is not the dataset_id", dataset_key))
    }

    # Read as `dataset_test()` reads it, typed, since `custom_R_code` expects that
    data <- util_read_data(dataset_data_file(file.path(path_data, dataset_id)))
    data <- process_custom_code(metadata[["dataset"]][["custom_R_code"]])(data)
    traits <- metadata[["traits"]] %>% traits.use::convert_list_to_df2()
    source_ids <- dataset_test_source_id_values(metadata, traits, data)
    unmatched <- setdiff(source_ids, c(dataset_id, flat$key[flat$type == "source"]))
    if (length(unmatched) > 0) {
      issues <- c(issues, sprintf(
        "%d `source_id` value(s) name no `source` reference: %s%s",
        length(unmatched),
        paste(sprintf("`%s`", utils::head(unmatched, 3)), collapse = ", "),
        ifelse(length(unmatched) > 3, ", ...", "")))
    }
  }, error = function(e) {
    issues <<- c(issues, sprintf("could not be checked: %s", conditionMessage(e)))
  })

  issues
}


#' Add a categorical trait value substitution into a metadata file for a `dataset_id`
#'
#' `metadata_add_substitution` is used to align the categorical trait values used
#' by a contributor to the categorical values supported by the database. These values
#' are defined in the `traits.yml` file.
#'
#' @param dataset_id Identifier for a particular study in the database
#' @param trait_name The database defined name for a particular trait
#' @param find Trait value in the original data.csv file
#' @param replace Trait value supported by database
#' @param match Optional. `"word"` replaces `find` wherever it occurs as a whole
#'   word/phrase within a multi-value cell, leaving the rest of the cell
#'   untouched. Default `"value"` requires `find` to equal the entire cell, and
#'   is omitted from the written metadata to keep existing files unchanged.
#'
#' @return `metadata.yml` file with a substitution added
#' @export
metadata_add_substitution <- function(dataset_id, trait_name, find, replace, match = "value") {

  set_name <- "substitutions"
  metadata <- read_metadata_dataset(dataset_id)
  to_add <- list(trait_name = trait_name, find = find, replace = replace)
  if (match == "word") {
    to_add[["match"]] <- match
  }

  # Add `set_name` category if it doesn't yet exist
  if (all(is.na(metadata[[set_name]]))) {
    metadata[[set_name]] <- list()
  } else {
    # Check if find record already exists for that trait
    data <- traits.use::convert_list_to_df2(metadata[[set_name]])
    # Has to be rowwise (both conditions have to be true for a given row)
    if (nrow(data[data$trait_name == trait_name & data$find == find, ]) > 0) {
      message(
        sprintf(
          red("Substitution already exists for ") %+% green("'%s'") %+% red(" from trait ") %+% blue("`%s`") %+%
            red(" -> please review manually in %s"),
          find, trait_name, blue(metadata_path_dataset_id(dataset_id))
        ))
      return(invisible())
    }
  }

  metadata[[set_name]] <- util_append_to_list(metadata[[set_name]], to_add)
  message(
    sprintf(red("Adding substitution in %s") %+% red(" for trait ") %+% blue("`%s`") %+% red(": ") %+%
      green("'%s'") %+% red(" -> ") %+% green("'%s'"),
    blue(dataset_id), trait_name, find, replace)
  )
  write_metadata_dataset(metadata, dataset_id)

}


#' Add a dataframe of trait value substitutions into a metadata file for a dataset_id
#'
#' Existing substitutions are preserved: a new row updates the existing entry for
#' the same `trait_name`/`find` pair (with a message), and everything else already
#' in `metadata$substitutions` is left alone -- mirroring
#' `metadata_add_taxonomic_changes_list()`.
#'
#' @param dataset_id Identifier for a particular study in the database
#' @param substitutions Dataframe of trait value substitutions
#'
#'
#' @return `metadata.yml` file with multiple trait value substitutions added
#' @importFrom rlang .data
#' @export
metadata_add_substitutions_list <- function(dataset_id, substitutions) {

  # Read metadata
  metadata <- read_metadata_dataset(dataset_id)

  if (!all(is.na(metadata[["substitutions"]]))) {

    existing <- metadata[["substitutions"]] %>% traits.use::convert_list_to_df2()
    already_exist <- c()

    for (i in seq_len(nrow(substitutions))) {
      is_match <- existing$trait_name == substitutions$trait_name[i] & existing$find == substitutions$find[i]
      if (any(is_match)) {
        already_exist <- c(already_exist, substitutions$find[i])
      }
      existing <- existing[!is_match, ] %>% dplyr::bind_rows(substitutions[i, ])
    }

    if (length(already_exist) > 0) {
      message(
        sprintf(
          green("%s") %+% red(" already exist(s) in `substitutions` and is being overwritten"),
          paste(already_exist, collapse = ", ")
        ))
    }

    substitutions <- existing %>% dplyr::arrange(.data$trait_name, .data$find)
  }

  # Split into single-row lists, dropping any unused optional field (e.g. `match`
  # left `NA` for a row that doesn't use it) so untouched rows keep their original shape
  metadata$substitutions <-
    substitutions %>%
    dplyr::group_split(.data$trait_name, .data$find) %>%
    lapply(function(row) Filter(Negate(is.na), as.list(row)))

  # Write metadata
  write_metadata_dataset(metadata, dataset_id)

}


#' Substitutions from a dataframe
#' @description Function that simultaneously adds many trait value replacements, potentially
#' across many `trait_name`'s and `dataset_id`'s, to the respective `metadata.yml` files.
#' This function will be used to quickly re-align/re-assign trait values across all studies.
#'
#' @param dataframe_of_substitutions Dataframe with columns indicating `dataset_id`, `trait_name`,
#' original trait values (`find`), and database aligned trait value (`replace`)
#' @param dataset_id Name of column containing study `dataset_id`(s) in database
#' @param trait_name Name of column containing trait name(s) for which a trait value replacement needs to be made
#' @param find Name of column containing trait values submitted by the contributor for a data observation
#' @param replace Name of column containing database aligned trait values
#' @param match Optional. Name of column containing `"word"` or `"value"` (or `NA`)
#'   for each row -- see `metadata_add_substitution()`. When omitted, every row is
#'   added as `match: value` (today's default, exact whole-cell match).
#'
#' @importFrom rlang .data
#'
#' @return Modified metadata files with trait value replacements
#' @export
#'
#' @examples \dontrun{
#' read_csv("export/dispersal_syndrome_substitutions.csv") %>%
#'   select(-extra) %>%
#'   filter(dataset_id == "Angevin_2011") -> dataframe_of_substitutions
#' metadata_add_substitutions_table(dataframe_of_substitutions, dataset_id, trait_name, find, replace)
#' }
metadata_add_substitutions_table <- function(dataframe_of_substitutions, dataset_id, trait_name, find, replace, match = NULL) {

  # Throw error if the column doesn't exist in the dataframe
  for (col in c(dataset_id, trait_name, find, replace, match)) {
    if (!col %in% names(dataframe_of_substitutions)) {
      stop(sprintf(green("'%s'") %+% red(" is not a column in the substitutions table"), col))
    }
  }

  set_name <- "substitutions"

  # Detect studies with no substitutions versus existing substitutions
  empty_substitutions <- list()
  existing_substitutions <- list()

  for (dataset in unique(dataframe_of_substitutions[[dataset_id]])) {

    metadata <- read_metadata_dataset(dataset)
    if (all(is.na(metadata[[set_name]]))) {
      empty_substitutions <- append(empty_substitutions, dataset)
    } else {
      existing_substitutions <- append(existing_substitutions, dataset)
    }

  }

  # Split dataframe of substitutions by row
  dataframe_of_substitutions <-
    dataframe_of_substitutions %>%
    dplyr::mutate(rows = dplyr::row_number()) %>%
    dplyr::group_split(.data$rows)

  # Add substitutions to metadata files
  for (i in 1:max(dataframe_of_substitutions)$rows) {

    metadata <- read_metadata_dataset(dataframe_of_substitutions[[i]][[dataset_id]])

    to_add <- list(
      trait_name = dataframe_of_substitutions[[i]][[trait_name]],
      find = dataframe_of_substitutions[[i]][[find]],
      replace = dataframe_of_substitutions[[i]][[replace]]
    )
    if (!is.null(match) && identical(dataframe_of_substitutions[[i]][[match]], "word")) {
      to_add[["match"]] <- "word"
    }
    # If `substitutions` is empty, make new list
    if (all(is.na(metadata[[set_name]]))) {

      metadata[[set_name]] <- list()

    } else {

      data <- traits.use::convert_list_to_df2(metadata[[set_name]])
      # Check whether the same `find` value for a given `trait_name` already exists
      if (nrow(data[data$trait_name == to_add$trait_name & data$find == to_add$find, ]) > 0) {
        message(
          sprintf(
            red("Substitution in %s") %+% red(" for trait ") %+% blue("`%s`") %+% red(": ") %+% green("'%s'") %+%
              red(" already exists, but new substitution has been added\n\tPlease review manually"),
            blue(dataframe_of_substitutions[[i]][[dataset_id]]), to_add$trait_name, to_add$find
          ))
      }

    }

    metadata[[set_name]] <- util_append_to_list(metadata[[set_name]], to_add)
    write_metadata_dataset(metadata, dataframe_of_substitutions[[i]][[dataset_id]])

  }

  if (length(empty_substitutions) > 0) {
    message(
      sprintf(
        red("Substitutions have been added for %s"),
        blue(paste(empty_substitutions %>% unique, collapse = ", ")))
    )
  }

  if (length(existing_substitutions) > 0) {
    message(sprintf(
      red("Substitutions were appended to existing substitutions in %s"),
      blue(paste(existing_substitutions %>% unique, collapse = ", "))
    ))
  }

}


#' Add a taxonomic change into the `metadata.yml` file for a `dataset_id`
#'
#' Add a single taxonomic change into the `metadata.yml` file for a specific study.
#'
#' @param dataset_id Identifier for a particular study in the database
#' @param find Original name used by the contributor
#' @param replace Taxonomic name accepted by APC or APNI
#' @param reason Reason for taxonomic change
#' @param taxonomic_resolution The rank of the most specific taxon name (or scientific name)
#' to which a submitted orignal name resolves
#' @param overwrite Parameter indicating whether preexisting find-replace entries should be overwritten. Defaults to `true`
#'
#' @return `metadata.yml` file with taxonomic change added
#' @export
metadata_add_taxonomic_change <- function(dataset_id, find, replace, reason, taxonomic_resolution, overwrite = TRUE) {

  if (length(replace) > 1) {
    stop(sprintf(red("Cannot replace with two names! (for ") %+% green("'%s' ") %+% red("-> ") %+%
      green("'%s'") %+% red(")\n"), find, replace))
  }
  set_name <- "taxonomic_updates"
  metadata <- read_metadata_dataset(dataset_id)

  to_add <- dplyr::tibble(find = find, replace = replace, reason = reason, taxonomic_resolution = taxonomic_resolution)

  # Add `set_name` category if it doesn't yet exist
  if (all(is.na(metadata[[set_name]]))) {
    data <- to_add
  } else {
    data <- traits.use::convert_list_to_df2(metadata[[set_name]])
    # Check if find record already exists for that trait
    if (find %in% data$find) {
      # If overwrite set to false, don't add a new substitution
      if (overwrite == FALSE) {
        message(sprintf(red("Substitution already exists for ") %+% green("'%s'"), find))
        return(invisible())
      # Default is to overwrite existing substitution
      } else {
        message(sprintf(red("Existing substitution will be overwritten for ") %+% green("'%s'"), find))
        data <- data %>%
          dplyr::filter(.data$find != to_add$find) %>%
          dplyr::bind_rows(to_add) %>%
          dplyr::filter(!.data$find == replace) %>%
          dplyr::arrange(.data$find)
      }
    } else {
      data <- dplyr::bind_rows(data, to_add) %>%
        dplyr::filter(!.data$find == replace) %>%
        dplyr::arrange(.data$find)
    }
  }

  metadata[[set_name]] <- data

  message(
    sprintf(red("\tAdding taxonomic change in %s") %+% red(": ") %+% green("'%s'") %+% red(" -> ") %+%
      green("'%s'") %+% red("(%s)"),
    blue(dataset_id), find, replace, reason)
  )

  # Write metadata
  write_metadata_dataset(metadata, dataset_id)

}


#' Add a list of taxonomic updates into a metadata file for a `dataset_id`
#'
#' Add multiple taxonomic changes to the `metadata.yml` file using a dataframe
#' containing the taxonomic changes to be made.
#'
#' @param dataset_id Identifier for a particular study in the database
#' @param taxonomic_updates Dataframe of taxonomic updates
#'
#' @importFrom rlang .data
#' @return `metadata.yml` file with multiple taxonomic updates added
#' @export
metadata_add_taxonomic_changes_list <- function(dataset_id, taxonomic_updates) {

  # Read metadata
  metadata <- read_metadata_dataset(dataset_id)

  if (!all(is.na(metadata[["taxonomic_updates"]]))) {

    existing_updates <- metadata[["taxonomic_updates"]] %>% traits.use::convert_list_to_df2()
    already_exist <- c()

    for (i in seq_len(nrow(taxonomic_updates))) {
      # Check if the taxonomic update already exists
      if (taxonomic_updates[i, ]$find %in% existing_updates$find) {
        # Overwrite existing taxonomic update if TRUE
        existing_updates[which(existing_updates$find == taxonomic_updates[i, ]$find), ] <- taxonomic_updates[i, ]
        already_exist <- c(already_exist, taxonomic_updates[i, ]$find)
      } else {
        # Otherwise, bind to end of existing taxonomic updates
        existing_updates <- existing_updates %>% dplyr::bind_rows(taxonomic_updates[i, ])
      }
    }

    if (length(already_exist) > 0) {
      message(
        sprintf(
          green("%s") %+% red(" already exist(s) in `taxonomic_updates` and is being overwritten"),
          paste(already_exist, collapse = ", ")
      ))
    }
    # Write new taxonomic updates to metadata
    metadata$taxonomic_updates <- existing_updates %>% dplyr::arrange(.data$find) %>% dplyr::filter(!.data$find == .data$replace)
  } else {

    # Read in dataframe of taxonomic changes, split into single-row lists, and add to metadata file
    metadata$taxonomic_updates <- taxonomic_updates %>% dplyr::filter(!.data$find == .data$replace)
  }

  # Write metadata
  write_metadata_dataset(metadata, dataset_id)

}


#' Exclude observations in a yaml file for a `dataset_id`
#'
#' @param dataset_id Identifier for a particular study in the database
#' @param variable Variable name
#' @param find Term to find by
#' @param reason Reason for exclusion
#'
#' @return `metadata.yml` file with excluded observations
#' @export
metadata_exclude_observations <- function(dataset_id, variable, find, reason) {

  set_name <- "exclude_observations"
  metadata <- read_metadata_dataset(dataset_id)

  to_add <- list(variable = variable, find = find, reason = reason)

  # Add `set_name` category if it doesn't yet exist
  if (all(is.na(metadata[[set_name]]))) {
    metadata[[set_name]] <- list()
  } else {
    # Check if find record already exists for that trait
    data <- traits.use::convert_list_to_df2(metadata[[set_name]])

    if (nrow(data[data$find == find & data$variable == variable, ]) > 0) {
      message(sprintf(red("Exclusion already exists for ") %+% green("'%s'"), find))
      return(invisible())
    }
  }

  metadata[[set_name]] <- util_append_to_list(metadata[[set_name]], to_add)

  message(
    sprintf(blue("%s") %+% red(" - excluding ") %+% blue("`%s`") %+% red(": ") %+% green("'%s'") %+% red(" (%s)"),
    dataset_id, variable, find, reason)
  )
  write_metadata_dataset(metadata, dataset_id)

}


#' Update a taxonomic change into a yaml file for a `dataset_id`
#'
#' @param dataset_id Identifier for a particular study in the database
#' @param find Original taxonomic name
#' @param replace Updated taxonomic name to replace original taxonomic name
#' @param reason Reason for change
#' @param taxonomic_resolution The rank of the most specific taxon name (or scientific name)
#' to which a submitted orignal name resolves
#'
#' @return `metadata.yml` file with added substitution
#' @export
metadata_update_taxonomic_change <- function(dataset_id, find, replace, reason, taxonomic_resolution) {

  set_name <- "taxonomic_updates"
  metadata <- read_metadata_dataset(dataset_id)

  if (!all(is.na(metadata[[set_name]]))) {
    data <- traits.use::convert_list_to_df2(metadata[[set_name]])
  }

  # Check if `taxonomic_updates` doesn't exist or if substitution does not exist
  if (all(is.na(metadata[[set_name]])) || !find %in% data$find) {
    message(
      sprintf(red("Substitution for ") %+% green("'%s'") %+% red(" in %s") %+% red(" does not exist"),
      find, blue(dataset_id)))
    return(invisible())
  }

  i <- match(find, data$find)

  metadata[[set_name]][[i]][["replace"]] <- replace
  metadata[[set_name]][[i]][["reason"]] <- reason
  metadata[[set_name]][[i]][["taxonomic_resolution"]] <- taxonomic_resolution
  message(
    sprintf(red("Updating taxonomic change in %s") %+% red(": ") %+% green("'%s'") %+% red(" -> ") %+%
      green("'%s'") %+% red(" (%s)"),
    blue(dataset_id), find, replace, reason)
  )

  write_metadata_dataset(metadata, dataset_id)

}


#' Remove a taxonomic change from a yaml file for a `dataset_id`
#'
#' @param dataset_id Identifier for a particular study in the database
#' @param find Taxonomic name to find
#'
#' @return `metadata.yml` file with a taxonomic change removed
#' @export
metadata_remove_taxonomic_change <- function(dataset_id, find) {

  set_name <- "taxonomic_updates"
  metadata <- read_metadata_dataset(dataset_id)

  # If `taxonomic_updates` section is empty
  if (all(is.na(metadata[[set_name]]))) {
    message(sprintf(red("No taxonomic changes in %s") %+% red(" to remove"), blue(dataset_id)))
    return(invisible())
  } else {
    # Check if taxonomic change does not exist
    data <- traits.use::convert_list_to_df2(metadata[[set_name]])
    if (!find %in% data$find) {
      message(
        sprintf(
          red("Taxonomic change in %s") %+% red(" for ") %+% green("'%s'") %+% red(" does not exist"),
          blue(dataset_id), find
        ))
      return(invisible())
    }
  }

  i <- data$find == find
  metadata[[set_name]][which(i)] <- NULL

  # If no more taxonomic changes exist, change `taxonomic_updates` section to NA
  if (length(metadata[[set_name]]) == 0) {
    metadata[[set_name]] <- NA
  }

  message(sprintf(red("Taxonomic change in %s") %+% red(" for ") %+% green("'%s'") %+% red(" removed"), blue(dataset_id), find))
  write_metadata_dataset(metadata, dataset_id)

}


#' Find `dataset_id`'s with a given taxonomic change
#'
#' @param find Name of original species
#' @param replace Name of replacement species, default = NULL
#' @param studies Name of studies to look through, default = NULL
#'
#' @importFrom stringr str_remove_all str_replace_all
#' @export
metadata_find_taxonomic_change <- function(find, replace = NULL, studies = NULL) {

  if (is.null(studies))
    studies <- dirname(dir("data", pattern = "metadata.yml", recursive = TRUE))

  f <- file.path("data", studies, "metadata.yml")

  contents <- lapply(f, function(x) paste0(readLines(x, encoding = "UTF-8"), collapse = "\n"))

  if (!is.null(replace))
    txt <- sprintf("- find: %s\n  replace: %s", find, replace)
  else
    txt <- sprintf("- find: %s\n", find)
  i <- sapply(contents, function(s) any(grepl(txt, s, fixed = TRUE)))

  if (length(studies[i]) > 0) {
    if (!is.null(replace))
      message(
        sprintf(red("The following studies contain ") %+% green("'find: %s'") %+% red(" and ") %+%
          green("'replace: %s'") %+% red(": %s"),
        find, replace, blue(paste(studies[i], collapse = ", ")))
      )
    else
      message(
        sprintf(red("The following studies contain ") %+% green("'find: %s'") %+% red(": %s"),
        find, blue(paste(studies[i], collapse = ", ")))
      )
  } else {
    if (!is.null(replace))
      message(
        sprintf(red("No studies contain ") %+% green("'find: %s'") %+% red(" and ") %+%
          green("'replace: %s'"), find, replace)
      )
    else
      message(
        sprintf(red("No studies contain ") %+% green("'find: %s'"), find)
      )
  }

}


#' Update the `remake.yml` file with new studies
#'
#' `build_setup_pipeline` rewrites the `remake.yml` file to include new
#' studies.
#'
#' @param dataset_ids `dataset_id`'s to include; by default includes all
#' @param method Approach to use in build. `"base"` writes a plain `build.R`
#'  that rebuilds everything; `"furrr"` does the same in parallel; `"remake"`
#'  and `"targets"` write a pipeline that caches, so that editing one dataset
#'  rebuilds only that dataset. `"targets"` is the maintained, CRAN-available
#'  option of the two.
#' @param database_name Name of database to be built
#' @param template Template used to build
#' @param workers Number of workers/parallel processes to use when using
#' method = "furrr" or method = "targets"
#'
#' @return Updated pipeline file: `build.R` for `"base"` and `"furrr"`,
#'  `remake.yml` for `"remake"`, `_targets.R` for `"targets"`
#'
#' @section Using the `targets` pipeline:
#'
#' `method = "targets"` writes `_targets.R`, and building from it is three
#' steps rather than one. The other three methods return the database from a
#' single call, so the habits they teach do not carry over:
#'
#' ```
#' build_setup_pipeline(method = "targets", database_name = "austraits")
#' targets::tar_make()                       # rebuild the compilation
#' austraits <- targets::tar_read(austraits) # load it into your session
#' build_export("austraits")                 # write export/data/curr
#' ```
#'
#' `targets::tar_make()` returns nothing. It builds into the `_targets/` store
#' and prints what it did, so the direct translation of
#' `austraits <- remake::make("austraits")` leaves you holding `NULL`. Use
#' [targets::tar_read()] to read the built compilation back.
#'
#' `tar_make()` also does not write `export/data/curr`. That write is around a
#' third of a one-dataset rebuild and is a publishing step rather than part of
#' checking a dataset, so [build_export()] does it when it is wanted. Pass
#' [build_export()] the same `database_name` given here.
#'
#' `tar_make()` prints two lines per target, several hundred on a large
#' compilation, and in the order its scheduler reaches them rather than
#' alphabetically. Neither is adjustable: `targets` collapses only dynamic
#' branches into a progress bar, and it deprecated target priorities in 1.10.1
#' when it moved to the current scheduler, so execution order is no longer
#' controllable. `targets::tar_make(reporter = "silent")` builds quietly, and
#' `targets::tar_config_set(reporter_make = "silent")` sets that for the
#' repository.
#'
#' @section Post-build step:
#'
#' Every pipeline calls [build_post_process()] after [build_add_version()] and
#' before the database is saved. It runs `post_build()` from `R/post_build.R`
#' if the repository has that file, and otherwise does nothing, so the call is
#' written whether or not the file exists and adding one later needs no change
#' to the pipeline. `targets` notices the file being added, edited or deleted.
#' `remake` cannot depend on a file that may not exist, so it tracks
#' `R/post_build.R` only if the file existed when the pipeline was set up:
#' re-run `build_setup_pipeline()` after adding or removing it, as after adding
#' a dataset.
#'
#' Because it runs on every rebuild of the combined database, `post_build()`
#' should be quick. Outputs wanted only when the database is published, such as
#' a flattened copy or parquet files, go in `post_export()` in
#' `R/post_export.R`, which no pipeline runs: [build_post_export()] runs it,
#' from a repository's release script, and so does [build_export()] after a
#' `targets` build.
#'
#' @seealso [build_export()], [build_post_process()], [build_post_export()]
#' @export
build_setup_pipeline <- function(dataset_ids = dir("data"),
                                 method = "base",
                                 database_name = "database",
                                 template = select_pipeline_template(method),
                                 workers = 1
                                 ) {

  if (!method %in% c("base", "remake", "furrr", "targets")) {
    stop(sprintf("Invalid method selected in `build_setup_pipeline`: %s", method))
  }

  path <- "data"

  if (!file.exists(path)) {
    stop("cannot find data directory: ", path)
  }

  # Check directories have both their metadata and their data (`data.csv`,
  # `data.parquet` or a `data.parquet/` folder)
  has_both_files <-
    sapply(
      dataset_ids,
      function(id) {
        file.exists(sprintf("%s/%s/metadata.yml", path, id)) &&
          !is.na(dataset_data_file(sprintf("%s/%s", path, id), must_exist = FALSE))
      }
    )

  dataset_ids <- dataset_ids[has_both_files]

  message(green(sprintf("Setting up build pipeline for %s studies, using `%s` method", length(dataset_ids), method)))

  # `dataset_configure()` reads some of a dataset's files for itself: a csv its
  # `locations:` names, and a .yml or .bib file its `source:` or `secondary:`
  # reference list names. The pipeline has to declare each as a dependency, or
  # editing it would not trigger a rebuild
  vals <- list(
    dataset_ids = unname(lapply(dataset_ids, function(id) {
      files <- pipeline_dataset_files(sprintf("%s/%s/metadata.yml", path, id))
      list(
        dataset_id = id,
        data_file = basename(dataset_data_file(sprintf("%s/%s", path, id))),
        files = unname(Map(function(name, file) list(name = name, file = file),
                           names(files), files)),
        # FALSE, not an empty list -- whisker renders a section for any
        # non-false value
        has_files = length(files) > 0
      )
    })),
    dataset_ids_vector =
      sprintf("c(%s)", sprintf("'%s'", dataset_ids) %>% paste(collapse = ", ")),
    path = path,
    database_name = database_name,
    workers = workers,
    parallel = workers > 1,
    # Only `remake` uses this: it cannot depend on a file that may not exist,
    # so it tracks `R/post_build.R` only if the file is there now
    post_build_file = file.exists("R/post_build.R")
    )

  # Setup pipeline based on selected method for building
  pipeline <- whisker::whisker.render(template, data = vals)

  if (method == "base") {
    writeLines(pipeline, "build.R")
    message(green("\t-> build compilation using file `build.R`"))
  }

  if (method == "furrr") {
    writeLines(pipeline, "build.R")
    message(green("\t-> build compilation using file `build.R`"))

    if (workers == 1) {
      message(green("\nSpecify number of workers to use with the `workers` argument (default = 1)"))
    }

  }

  if (method == "remake") {
    writeLines(pipeline, "remake.yml")
    message(green("\t-> build compilation using file `remake.yml`"))
  }

  if (method == "targets") {
    writeLines(pipeline, "_targets.R")
    # Three separate steps, each of which the `remake` idiom gets wrong:
    # `tar_make()` returns nothing rather than the database, and it does not
    # write the export. Name the actual database, so the lines can be pasted.
    message(green("\t-> build compilation using file `_targets.R`, via `targets::tar_make()`"))
    message(green(sprintf(
      "\t-> then `targets::tar_read(%s)` to load it; `tar_make()` itself returns nothing",
      database_name)))
    message(green(sprintf(
      "\t-> then `build_export(\"%s\")` to write export/data/curr, and run any `post_export()`, which `tar_make()` leaves alone",
      database_name)))
  }

  # Check file R/custom_R_code.R exists
  filename <- "R/custom_R_code.R"
  if (!file.exists(filename)) {
    dir.create("R", FALSE)
    writeLines("\n# Put any functions you use in custom R code here\n\n", "R/custom_R_code.R")
  }

  # Check taxon list exists
  filename <- "config/taxon_list.csv"

  if (!file.exists(filename)) {
    dplyr::tibble(
      aligned_name = character(),
      taxonomic_dataset = character(),
      aligned_scientific_name_id = character(),
      aligned_name_taxonomic_status = character(),
      aligned_name_alternative_taxonomic_status = character(),
      taxon_name = character(),
      taxon_id = character(),
      scientific_name_authorship = character(),
      taxon_rank = character(),
      taxonomic_status = character(),
      family = character(),
      taxon_distribution = character(),
      establishment_means = character(),
      scientific_name = character(),
      scientific_name_id = character()
    ) %>% readr::write_csv(filename)
  }
}


#' Files a dataset's `metadata.yml` names, which a pipeline must depend on
#'
#' @param path Location of the metadata file
#'
#' @return A named character vector of file names relative to the dataset's
#'   folder: `locations` for a csv `locations:` names, and `sources` and
#'   `secondary_sources` for a .yml or .bib file the `source:` or `secondary:`
#'   reference list names. The names become part of the pipeline's target
#'   names, `file_<dataset_id>_<name>`.
#' @noRd
pipeline_dataset_files <- function(path) {
  declared <- yaml::read_yaml(path)
  # A `source:` that is not a mapping, such as `.na`, names no files, and
  # indexing into it would stop the whole pipeline being written;
  # `dataset_test()` is what reports it
  source <- if (is.list(declared[["source"]])) declared[["source"]]
  code <- if (is.list(declared[["dataset"]])) declared[["dataset"]][["custom_R_code"]]
  candidates <- list(
    locations = declared[["locations"]],
    sources = source[["source"]],
    secondary_sources = source[["secondary"]],
    custom_R_code = if (util_custom_code_is_file(code)) util_custom_code_trim(code)
  )
  is_file <- c(
    util_locations_is_file(candidates$locations),
    util_sources_is_file(candidates$sources),
    util_sources_is_file(candidates$secondary_sources),
    !is.null(candidates$custom_R_code)
  )
  vapply(candidates[is_file], identity, character(1))
}


#' Write a built database to `export/data/curr`
#'
#' The `targets` pipeline rebuilds the compilation but does not write the
#' exported `.rds`: that write is around a third of a one-dataset rebuild, and
#' it is a publishing step rather than part of checking a dataset. This writes
#' it, reading the compilation `targets::tar_make()` has already built, then
#' runs the repository's `post_export()` from `R/post_export.R`, if it has one,
#' into the same directory (see [build_post_export()]).
#'
#' @param database_name Name of the database, matching the one given to
#'  [build_setup_pipeline()]. A pipeline set up with a `database_name` other
#'  than the default must be exported with that same name.
#' @param path Directory to write into
#'
#' @return The path of the `.rds` written, invisibly
#' @seealso [build_setup_pipeline()], [build_post_export()]
#' @export
#' @examples
#' \dontrun{
#' build_setup_pipeline(method = "targets", database_name = "austraits")
#' targets::tar_make()
#' build_export("austraits")
#' }
build_export <- function(database_name = "database",
                         path = file.path("export", "data", "curr")) {

  util_require_package(
    "targets",
    "to read the database built by the `targets` pipeline"
  )

  # `tar_read_raw()` reports only "target <name> not found", which does not say
  # that the name is the `database_name` the pipeline was set up with. Someone
  # who used a non-default name and then ran a bare `build_export()`, as the
  # setup message used to tell them to, hit exactly that.
  database <- tryCatch(
    targets::tar_read_raw(database_name),
    error = function(e) {
      stop(sprintf(
        paste0(
          "cannot read `%s` from the targets store: %s\n",
          "  `database_name` must match the one given to ",
          "`build_setup_pipeline()`,\n",
          "  and `targets::tar_make()` must have built it. ",
          "`targets::tar_manifest()` lists the pipeline's targets."
        ),
        database_name, conditionMessage(e)
      ), call. = FALSE)
    }
  )

  dir.create(path, showWarnings = FALSE, recursive = TRUE)
  file <- file.path(path, paste0(database_name, ".rds"))
  saveRDS(database, file)

  message(green(sprintf("\t-> written to `%s`", file)))

  build_post_export(database, path)

  invisible(file)
}


select_pipeline_template <- function(method) {

  file <-
  switch(method,
    base = "build_base.whisker",
    remake = "build_remake.whisker",
    furrr = "build_furrr.whisker",
    targets = "build_targets.whisker",
    default = "build_base.whisker"
  )

  readLines(system.file("support", file, package = "traits.build"))
}

#' Find list of unique datasets within compilation containing specified taxa
#'
#' @param taxa A vector which contains species names
#' @param database A compiled database
#' @param original_name Logical; if TRUE use column in compilation which contains original
#' species names, default = FALSE
#'
#' @importFrom rlang .data
#' @return List of unique datasets within compilation containing each taxon
#' @export
dataset_find_taxon <- function(taxa, database, original_name = FALSE) {

  data <- database$traits

  if (!original_name) {
    data <- data %>%
      dplyr::select(dplyr::all_of(c("taxon_name", "dataset_id"))) %>%
      dplyr::rename("name" = "taxon_name") %>%
      dplyr::distinct()
  } else {
    data <- data %>%
      dplyr::select(dplyr::all_of(c("original_name", "dataset_id"))) %>%
      dplyr::rename("name" = "original_name") %>%
      dplyr::distinct()
  }

  f <- function(sp) {
    datasets <-
      dplyr::filter(data, .data$name == sp) %>%
      dplyr::pull(.data$dataset_id) %>%
      unique()
    names(datasets) <- sp
    return(datasets)
  }

  if (length(taxa) == 1) {
    f(taxa)
  } else {
    lapply(taxa, f)
  }
}
