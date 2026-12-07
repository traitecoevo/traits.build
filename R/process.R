#' Configure AusTraits database object
#'
#' Creates the config object which gets passed onto `dataset_process`. The config list contains
#' the subset of definitions and unit conversions for those traits for a each study.
#' `dataset_configure` is used in the `remake::make` process to configure individual studies mapping the
#' individual traits found in that study along with any relevant unit conversions
#' and definitions. `dataset_configure` and `dataset_process` are applied to every study
#' in the `remake.yml` file.
#'
#' @param filename_metadata Metadata yaml file for a given study
#' @param definitions Definitions read in from the `traits.yml`
#'
#' @return List with `dataset_id`, `metadata`, `definitions` and `unit_conversion_functions`
#' @importFrom purrr map_chr
#' @importFrom dplyr filter
#' @importFrom rlang .data
#' @importFrom lubridate dmy
#' @export
#'
#' @examples
#' \dontrun{
#' dataset_configure("data/Falster_2003/metadata.yml", read_yaml("config/traits.yml"))
#' }
dataset_configure <- function(
  filename_metadata,
  definitions) {

  dataset_id <- basename(dirname(filename_metadata))

  # Read metadata
  metadata <- read_metadata(filename_metadata)

  # Table of trait_mapping
  trait_mapping <-
    metadata[["traits"]] %>%
    util_traits_to_df() %>%
    dplyr::filter(!is.na(.data$trait_name))

  # Subset of definitions
  definitions <-
    definitions$elements[names(definitions$elements) %in% trait_mapping$trait_name]

  list(dataset_id = dataset_id,
       metadata = metadata,
       definitions = definitions)
}

#' Load Dataset
#'
#' `dataset_process` is used to load individual studies using the config file generated
#' from `dataset_configure()`. `dataset_configure` and `dataset_process` are applied to every
#' study in the `remake.yml` file.
#'
#' @param filename_data_raw The dataset's data: its `data.csv`, its `data.parquet`, or its folder
#'   `data.parquet/` of Parquet files, as [dataset_data_file()] finds them
#' @param config_for_dataset Config settings generated from `dataset_configure()`
#' @param schema Schema for traits.build
#' @param resource_metadata Metadata about the traits compilation read in from the config folder.
#' Its optional `trait_value_term_order` (`alphabetical`, the default, or `input_order`) sets
#' whether the terms of a multi-term trait value are sorted or keep the source's order; see
#' [util_trait_value_term_order()]. Its optional `additional_traits_table_fields` adds the
#' database's own columns to the `traits` table, each set by a dataset like `measurement_remarks`;
#' see [util_additional_traits_table_fields()].
#' @param unit_conversion_functions `unit_conversion.csv` file read in from the config folder
#' @param filter_missing_values Default filters missing values from the excluded data table;
#' change to false to see the rows with missing values
#'
#' @return List, AusTraits database object
#' @export
#' @importFrom dplyr select mutate filter arrange distinct full_join everything any_of
#' @importFrom tidyr spread
#' @importFrom purrr reduce map_chr
#' @importFrom rlang .data
#'
#' @examples
#' \dontrun{
#' dataset_process("data/Falster_2003/data.csv", dataset_configure("data/Falster_2003/metadata.yml",
#' read_yaml("config/traits.yml")),
#' get_schema(),
#' get_schema("config/metadata.yml", "metadata"),
#' get_unit_conversions("config/unit_conversions.csv"))
#' }
dataset_process <- function(filename_data_raw,
                            config_for_dataset,
                            schema,
                            resource_metadata,
                            unit_conversion_functions,
                            filter_missing_values = TRUE) {

  dataset_process_worker(
    filename_data_raw, config_for_dataset, schema, resource_metadata, unit_conversion_functions,
    filter_missing_values = filter_missing_values
  )
}

#' Process a dataset, optionally from data that has already been read
#'
#' The body of [dataset_process()]. `dataset_test()` has already read the data
#' and run its `custom_R_code` before it builds the dataset, and passes the
#' result as `data`, so a large dataset is not read and transformed twice.
#' `data` must be exactly what reading `filename_data_raw` and running the
#' dataset's `custom_R_code` gives; `NULL`, the default, does both here.
#'
#' @inheritParams dataset_process
#' @param data The dataset's data after its `custom_R_code`, or `NULL`
#' @return As [dataset_process()]
#' @noRd
dataset_process_worker <- function(filename_data_raw,
                                   config_for_dataset,
                                   schema,
                                   resource_metadata,
                                   unit_conversion_functions,
                                   filter_missing_values = TRUE,
                                   data = NULL) {

  dataset_id <- config_for_dataset$dataset_id
  metadata <- config_for_dataset$metadata
  definitions <- config_for_dataset$definitions

  # How to write the terms of a multi-term value; checked before any work is done
  term_order <- util_trait_value_term_order(resource_metadata)

  # The database's own columns of the traits table, if any. Added to the
  # schema, which fixes the table's columns and is exported with the database
  additional_fields <- util_additional_traits_table_fields(resource_metadata)
  schema <- util_schema_add_traits_table_fields(schema, additional_fields)

  # Each check on a trait's values is chosen by its `type`, so a trait whose
  # type is missing or misspelt would have its values pass through unchecked
  unsupported_types <- util_unsupported_trait_types(definitions, schema)
  if (length(unsupported_types) > 0) {
    stop(
      sprintf(
        "Dataset %s uses %s whose `type` in `traits.yml` is not one of %s: %s",
        dataset_id,
        ifelse(length(unsupported_types) > 1, "traits", "a trait"),
        paste(sprintf("`%s`", util_trait_types(schema)), collapse = ", "),
        paste(unsupported_types, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # Load and clean trait data. The pipe is lazy, so the date format is
  # checked before the data are read, whether or not they are passed in
  traits <-
    (if (is.null(data)) {
      util_read_data(filename_data_raw) %>%
        process_custom_code(metadata[["dataset"]][["custom_R_code"]])()
    } else {
      data
    }) %>%
    process_format_collection_date(metadata)

  # Load and process contextual data
  contexts <-
    metadata$contexts %>%
    process_format_contexts(dataset_id, traits, metadata$traits)

  # Load identifiers
  if ("identifiers" %in% names(metadata) && !all(is.na(metadata[["identifiers"]]))) {
    identifiers <-
      metadata[["identifiers"]] %>% traits.use::convert_list_to_df2()

    # A `var_in` naming a column that does not exist used to pass silently:
    # `process_add_all_columns()` creates the missing column as all-NA, and the
    # `!is.na(identifier_value)` filter below then drops every row, so the
    # dataset lost its identifiers with no error, warning or empty-table hint
    # (#232).
    #
    # Checked against `traits` rather than the raw csv header, because
    # `custom_R_code` has already run above and legitimately creates these
    # columns -- every dataset currently using this feature relies on that, so
    # validating the raw header would reject all of them.
    missing_var_in <- setdiff(identifiers$var_in, names(traits))

    if (length(missing_var_in) > 0) {
      stop(
        sprintf(
          paste0(
            "Dataset %s declares identifiers with `var_in` naming %s not present in the data: %s.\n",
            "  Available columns: %s\n",
            "  If the column is meant to be created by `custom_R_code`, check that it runs and spells the name identically."
          ),
          dataset_id,
          ifelse(length(missing_var_in) > 1, "columns", "a column"),
          paste(missing_var_in, collapse = ", "),
          paste(names(traits), collapse = ", ")
        ),
        call. = FALSE
      )
    }
  } else {
    identifiers <- list(
      "var_in",
      "identifier_type",
      "institution_code"
    )
  }

  # Load and clean trait data
  traits <-
    traits %>%
    process_parse_data(dataset_id, metadata, contexts, schema, identifiers, definitions,
                       additional_fields = names(additional_fields))

  # Context ids needed to continue processing
  context_ids <- traits$context_ids

  # Extract location data from metadata
  locations <-
    metadata$locations %>%
    process_format_locations(dataset_id, schema)

  traits <-
    traits$traits %>%
    process_add_all_columns(
      c(names(schema[["database"]][["elements"]][["traits"]][["elements"]]),
        "parsing_id", "location_name", "taxonomic_resolution", "methods", "unit_in", identifiers$var_in,
        process_trait_level_column(location_metadata_fields))
    )

  # Set `location_id`, and fill fields such as `life_stage` from the location's
  # properties, where the trait's own metadata does not set them
  traits <- traits %>% process_add_location_metadata(locations)

  # Those properties are now in the traits table, so not kept as properties
  locations <- locations %>% dplyr::filter(!(.data$location_property %in% location_metadata_fields))

  # Now that `collection_date` holds its final values, from metadata, data or
  # locations, write `unknown/yyyy` and `.na/yyyy` as the year alone
  if ("collection_date" %in% names(traits)) {
    traits[["collection_date"]] <- util_drop_unknown_collection_date_start(traits[["collection_date"]])
  }

  traits <- traits %>%
    process_flag_unsupported_traits(definitions) %>%
    process_flag_excluded_observations(metadata) %>%
    process_flag_unsupported_characters() %>%
    process_flag_unsupported_values(definitions) %>%
    process_convert_units(definitions, unit_conversion_functions) %>%
    process_flag_out_of_range_values(definitions) %>%
    process_create_observation_id(metadata) %>%
    process_taxonomic_updates(metadata) %>%
    # Sorting of data
    dplyr::mutate(
      # For cells with multiple values (separated by a space), drop repeated
      # values and, unless the database keeps the source's order, sort them
      # alphabetically. See `trait_value_term_order` in the schema. Only a
      # categorical value is a set of terms: a `text` value's words are in order
      value = ifelse(
        is.na(.data$error) & .data$trait_name %in% util_traits_of_type(definitions, "categorical"),
        util_separate_and_sort(.data$value, order = term_order), .data$value
      ),
      value_type = factor(.data$value_type, levels = names(schema$value_type$values))
      ) %>%
    dplyr::arrange(.data$observation_id, .data$trait_name, .data$value_type) %>%
    # Ensure everything converted to character type
    util_df_convert_character()

  # An observation with no `source_id` was collected in the dataset's own study, so
  # takes the `dataset_id`, the key of the dataset's own reference. Filled only
  # now because `source_id` is part of the `observation_id` hash: filling it
  # earlier would renumber the observations of a compilation that leaves some
  # observations blank
  traits[["source_id"]] <- dplyr::coalesce(traits[["source_id"]], traits[["dataset_id"]])

  # Separate identifiers into a standalone table that is in long format.
  # Needs to happen now after `observation_id` is set.

  identifiers_tmp <- traits %>%
    dplyr::select(dplyr::all_of(c("dataset_id", "observation_id", identifiers$var_in)))

  if (ncol(identifiers_tmp) >= 3) {
    identifiers_tmp <- identifiers_tmp %>%
      tidyr::pivot_longer(
        cols = 3:ncol(identifiers_tmp),
        names_to = "var_in", values_to = "identifier_value"
      ) %>%
      dplyr::left_join(identifiers, by = "var_in") %>%
      dplyr::select(dplyr::all_of(c(
        "dataset_id", "observation_id", "identifier_type", "institution_code", "identifier_value"
      ))) %>%
      dplyr::filter(!is.na(.data$identifier_value), !is.na(.data$observation_id)) %>%
      dplyr::arrange(.data$observation_id, .data$identifier_type) %>%
      dplyr::distinct()
  } else {
    identifiers_tmp <- tibble::tibble(
      dataset_id = character(0),
      observation_id = character(0),
      identifier_type = character(0),
      institution_code = character(0),
      identifier_value = character(0),
    )
  }

  traits <- traits %>%
    dplyr::select(-dplyr::all_of(identifiers$var_in))

  # Record contributors
  contributors <-
    metadata$contributors %>%
    process_format_contributors(dataset_id, schema)

  # Record sources
  # A file still written in an old shape (`primary`, `original_source`,
  # `secondary_01`, ...) stops here, naming the entry to convert
  sources <-
    util_flatten_sources(metadata$source)$entry %>%
    lapply(util_list_to_bib) %>%
    purrr::reduce(c)

  # Record methods
  methods <- process_format_methods(metadata, dataset_id, sources, contributors, names(additional_fields))

  # Retrieve taxonomic details for known species
  taxonomic_updates <-
    traits %>%
    dplyr::select(
      dplyr::all_of(
        c("dataset_id", "original_name", aligned_name = "taxon_name",
          taxonomic_resolution = "taxonomic_resolution"))
    ) %>%
    dplyr::distinct() %>%
    dplyr::arrange(.data$aligned_name)

  # Taxon names explicitly excluded in metadata also excluded from taxonomic updates table
  if (!is.na(metadata[["exclude_observations"]][1])) {
    taxa_to_exclude <-
      metadata[["exclude_observations"]] %>%
      traits.use::convert_list_to_df2() %>%
      dplyr::mutate(
        find = stringr::str_split(.data$find, ", ")
        ) %>%
      tidyr::unnest_longer("find") %>%
      dplyr::filter(.data$variable == "taxon_name")

    tmp <- taxa_to_exclude$find %>% process_standardise_names()

    taxonomic_updates <-
      taxonomic_updates %>%
      dplyr::filter(!.data$aligned_name %in% tmp)
  }

  ## A temporary dataframe created to generate and bind `method_id`,
  ## for instances where the same trait is measured twice using different methods

  # Test ABRS_2023

  tmp_bind <-
    metadata[["traits"]] %>%
    process_generate_method_ids()

  # Ensure correct order of columns in traits table
  # At this point, need to retain `taxonomic_resolution`, because taxa table & taxonomic_updates not yet assembled

  traits <-
    traits %>%
    # Need to remove blank column to bind in real one; blank exists because `method_id` in schema
    dplyr::select(-"method_id") %>%
    dplyr::left_join(
      by = c("trait_name", "methods"),
      tmp_bind
    ) %>%
    dplyr::select(
      dplyr::all_of(c(names(schema[["database"]][["elements"]][["traits"]][["elements"]]),
      "error", "taxonomic_resolution", "unit_in"))
    )

  # Remove missing values is specified
  if (filter_missing_values == TRUE) {
    traits <-
      traits %>% dplyr::filter(!(!is.na(.data$error) & (.data$error == "Missing value")))
  }

  # Update metadata
  metadata <- resource_metadata

  if (is.null(metadata[["related_identifiers"]][1])) {
    metadata[["related_identifiers"]] <- list()
  }

  metadata[["related_identifiers"]] <-
    util_append_to_list(
      metadata[["related_identifiers"]],
      list(
        related_identifier_type = "url",
        identifier = "https://github.com/traitecoevo/traits.build",
        relation_type = "isCompiledBy",
        resource_type = "software",
        version = as.character(utils::packageVersion("traits.build"))
      )
    )

  # The version of the data model the tables follow, which readers check
  # (traits.use#40), rather than the URL above
  metadata[["data_model_version"]] <- data_model_version()


  # Combine for final output
  ret <-
    list(
      traits = traits %>% dplyr::filter(is.na(.data$error)) %>% dplyr::select(-dplyr::all_of(c("error", "unit_in"))),
      locations = locations,
      contexts = context_ids$contexts %>% dplyr::select(-dplyr::any_of(c("var_in"))),
      methods = methods,
      excluded_data = traits %>%
      dplyr::filter(!is.na(.data$error)) %>%
      dplyr::select(dplyr::all_of(c("error")), everything()) %>%
      dplyr::select(-dplyr::all_of(c("unit_in"))),
      taxonomic_updates = taxonomic_updates %>%
        dplyr::filter(.data$aligned_name %in% traits$taxon_name),
      taxa = taxonomic_updates %>%
        dplyr::select(dplyr::all_of(c(taxon_name = "aligned_name"))) %>%
        dplyr::distinct(),
      contributors = contributors,
      identifiers = identifiers_tmp,
      sources = sources,
      definitions = definitions,
      schema = schema,
      metadata = metadata,
      build_info = list(session_info = utils::sessionInfo())
    )

  class(ret) <- c("list", "traits.build")

  ret
}

#' Build dataset
#'
#' Build specified dataset. This function completes three steps, which can be executed separately if desired:
#' `dataset_configure`, `dataset_process`, `dataset_update_taxonomy`
#'
#' @param filename_metadata Metadata yaml file for a given study
#' @param filename_data_raw The dataset's data: its `data.csv`, its `data.parquet`, or its folder
#'   `data.parquet/` of Parquet files, as [dataset_data_file()] finds them
#' @param definitions Definitions read in from the `traits.yml`
#' @param unit_conversion_functions `unit_conversion.csv` file read in from the config folder
#' @param schema Schema for traits.build
#' @param resource_metadata metadata for the compilation
#' @param taxon_list Taxon list
#' @param filter_missing_values Default filters missing values from the excluded data table;
#' change to false to see the rows with missing values
#' @return List, AusTraits database object
#' @export
#'
#' @examples
#' \dontrun{
#' dataset_build(
#'   "data/Falster_2003/data.csv",
#'   "data/Falster_2003/metadata.yml",
#'   read_yaml("config/traits.yml"),
#'    get_unit_conversions("config/unit_conversions.csv"),
#'    get_schema(),
#'    get_schema("config/metadata.yml", "metadata"),
#'    read_csv_char("config/taxon_list.csv")
#' )
#' }
dataset_build <- function(
    filename_metadata,
    filename_data_raw,
    definitions,
    unit_conversion_functions,
    schema,
    resource_metadata,
    taxon_list,
    filter_missing_values = TRUE) {

  dataset_config <- dataset_configure(filename_metadata, definitions)
  dataset_raw <- dataset_process(
    filename_data_raw, dataset_config, schema, resource_metadata, unit_conversion_functions,
    filter_missing_values = filter_missing_values)
  dataset <- dataset_update_taxonomy(dataset_raw, taxon_list)

  dataset
}

#' Apply custom data manipulations
#'
#' Applies custom data manipulations if the metadata field `custom_R_code` is not empty
#' Otherwise no manipulations will be done by applying the `identity` function.
#' The code `custom_R_code` assumes a single input.
#'
#' Code written inline in `metadata.yml` has its white space squashed to single
#' spaces before it is parsed, so it cannot hold comments. Code read from a file
#' named by `custom_R_code` (see [read_metadata()]) is parsed as written,
#' comments and line breaks included; the value of its last expression is the
#' data.
#'
#' @param txt Character text within custom_R_code of a `metadata.yml` file, or
#'   the code of the file it names, as [read_metadata()] returns it
#'
#' @return character text containing custom_R_code if custom_R_code is not empty,
#' otherwise no changes are made
process_custom_code <- function(txt) {

  if (!is.null(txt) && !is.na(txt) && nchar(txt) > 0) {

    from_file <- !is.null(attr(txt, "custom_R_code_file"))

    # A file name not yet replaced by the file's code would otherwise fail in
    # `eval()` with "object not found", naming neither the file nor the cause
    if (!from_file && util_custom_code_is_file(txt)) {
      stop(
        sprintf(
          paste0(
            "`custom_R_code` names the file %s, which has not been read. ",
            "Read `metadata.yml` with `read_metadata()`, which reads the file in its place."
          ),
          util_custom_code_trim(txt)
        ),
        call. = FALSE
      )
    }

    txt2 <- util_custom_code_text(txt)
    # test: txt <-" '' \n Total of 23.5 bitcoins. "

    function(data) {
      envir <- new.env()
      # Read in extra functions used in custom R code
      if (file.exists("R/custom_R_code.R")) {
        source("R/custom_R_code.R", local = envir)
      }
      eval(parse(text = txt2), envir = envir)
    }

  } else {

    identity

  }

}

#' The code `process_custom_code()` parses from a `custom_R_code` entry
#'
#' Code read from a file is parsed as written. Code written inline has the
#' quotes, spaces and line breaks around it trimmed and its white space
#' squashed to single spaces, because YAML readers hand it over differently:
#' `yaml::read_yaml()` folds the lines, while [read_metadata()] keeps them.
#'
#' @param txt A `custom_R_code` entry with code in it
#' @return The text to parse
#' @noRd
util_custom_code_text <- function(txt) {
  if (!is.null(attr(txt, "custom_R_code_file"))) {
    return(as.character(txt))
  }
  # Trim white space, quotes, new line from front and back
  txt %>% stringi::stri_trim_both("[^'\"\\ \\n]", negate = FALSE) %>%
    # Squish internal white space, also removes new line characters
    stringr::str_replace_all("\\s+", " ")
}

#' Convert `collection_date` columns from the format declared in metadata
#'
#' Applies [util_format_collection_date()] to each `data.csv` column that a
#' `collection_date` field names, on the `dataset` block or on a trait, using
#' the dataset's `collection_date_format` and `collection_date_timezone`. It
#' runs after `custom_R_code`, so custom code can build or tidy a column first.
#' Values typed into `metadata.yml` itself are not converted: those are
#' written by the curator, so should already be standard. A dataset declaring
#' neither field is returned unchanged.
#'
#' @param data Tibble of `data.csv`, after `custom_R_code`
#' @param metadata Metadata for the dataset, as read by `read_metadata()`
#'
#' @return `data`, with its `collection_date` columns converted
#' @noRd
process_format_collection_date <- function(data, metadata) {

  format <- util_check_collection_date_format(metadata[["dataset"]][["collection_date_format"]])
  timezone <- util_check_collection_date_timezone(metadata[["dataset"]][["collection_date_timezone"]])

  if (length(format) == 0 && is.null(timezone)) {
    return(data)
  }

  columns <- c(
    metadata[["dataset"]][["collection_date"]],
    unlist(lapply(metadata[["traits"]], function(trait) trait[["collection_date"]]))
  )
  columns <- intersect(unique(columns[!is.na(columns)]), names(data))

  for (column in columns) {
    data[[column]] <- util_format_collection_date(data[[column]], format, timezone)
  }

  data
}

#' Create entity id
#'
#' Creates 3-part entity id codes that combine a segment for species, population,
#' and, when applicable, individual.
#' This depends upon a `parsing_id` being established when the `data.csv` file is first read in.
#'
#' @param data The traits table at the point where this function is called
#' @param metadata Yaml file with metadata
#'
#' @return Character string
process_create_observation_id <- function(data, metadata) {

  # Create four IDs: `population_id`, `individual_id`, `observation_id`, `repeat_measurements_id`

  # Create `population_id`

  # `population_id`'s are numbers assigned to unique combinations of
  # location_name, treatment_context_id and plot_context_id
  # Their purpose is to allow `population_level` measurements to be
  # easily mapped to individuals within the given population
  if (
    !all(is.na(data[["location_name"]])) ||
    !all(is.na(data[["plot_context_id"]])) ||
    !all(is.na(data[["treatment_context_id"]]))
  ) {
    data <- data %>%
      dplyr::mutate(
        population_id = paste(.data$location_name, .data$plot_context_id, .data$treatment_context_id, sep = "")
      )
  } else {
    data <- data %>%
      dplyr::mutate(
        population_id = NA_character_
      )
  }

  data <- data %>%
    dplyr::mutate(
      pop_id_segment = ifelse(
        (!is.na(.data$location_name) |
         !is.na(.data$treatment_context_id) |
         !is.na(.data$plot_context_id)) &
         .data$entity_type %in% c("individual", "population", "metapopulation"),
         process_generate_id(.data$population_id, ""),
         NA),
      pop_id_segment = ifelse(
        is.na(.data$pop_id_segment) & .data$entity_type %in% c("individual", "population", "metapopulation"),
        "pop_unk",
        .data$pop_id_segment),
      population_id = .data$pop_id_segment
    )

  ## Create `individual_id`

  # For datasets where there are individual-level measurements
  # (i.e. entity_type = `individual`), the `parsing_id` values
  # that were created in the `process_parse_data` function are
  # `individual_id`s.

  # There are 3 circumstances:

  # 1. There is an `individual_id` column read in through metadata$data
  #    and `parsing_id` is equivalent to `individual_id`.
  # 2. There is only a single observation for each individual,
  #    and therefore `parsing_id` values assigned based upon row number
  #    correctly identifies an individual. This includes instances where
  #    there is a `temporal context`, but different individuals were
  #    measured each time.
  # 3. There are multiple observations for each individual, but these are
  #    presented in the `data.csv` file as multiple columns and therefore
  #    row number correctly identifies an individual.

  # For datasets where an `individual_id` is not assigned via metadata$dataset
  if (all(is.na(data[["individual_id"]]))) {

    # Check which rows of data include individual-level measurements
    # (based on entity type)
    has_ind_value <-
      data %>%
        dplyr::filter(!is.na(.data$value)) %>%
        dplyr::group_by(.data$parsing_id) %>%
        dplyr::summarise(check_for_ind = any(stringr::str_detect(.data$entity_type, "individual"))) %>%
        dplyr::ungroup()

    # If yes, `individual_id` is copied from `parsing_id`
    # If no, `individual_id` is set to NA
    # This step is required so that for the final `individual_id`
    # only rows of data containing some individual-level data are numbered,
    # to avoid missing numbers in the `individual_id` sequence

    data <-
      data %>%
      dplyr::left_join(has_ind_value, by = "parsing_id") %>%
      dplyr::mutate(individual_id = ifelse(.data$check_for_ind == TRUE, .data$parsing_id, NA))

  # For datasets where an `individual_id` is assigned via metadata$dataset
  } else {

    # Replace NAs in `individual_id` column with `parsing_id`
    data <-
      data %>%
      dplyr::mutate(
        individual_id = ifelse(
          is.na(.data$individual_id) & .data$entity_type == "individual",
          .data$parsing_id, .data$individual_id
        ))
  }

  # Create final `individual_id` within each species and population
  # (as identified by their segment numbers)
  # The function `process_generate_id` ensures that values with the same
  # `parsing_id`/`individual_id` are given the same value
  # Numbered within each taxon and population in one pass over the table: a
  # grouped `mutate()` ran `process_generate_id()` once per group, and a
  # dataset with a location per record has about as many groups as rows
  ind_id <- process_generate_id_by_group(
    data[["individual_id"]], data[c("taxon_name", "population_id")]
  )
  ind_id_segment <- ifelse(
    !is.na(data[["individual_id"]]) & data[["entity_type"]] == "individual",
    ind_id,
    NA)
  ind_id_segment <- ifelse(
    is.na(ind_id_segment) & is.na(data[["entity_type"]]),
    ifelse(is.na(ind_id), NA_character_, paste0("entity_unk", ind_id)),
    ind_id_segment)

  data[["individual_id"]] <- ind_id_segment
  data[["check_for_ind"]] <- NA

  ## Create `observation_id` for a single set of trait measurements made on an entity
  #  (where an entity can be an individual, population, or taxon)

  i <- !is.na(data$value)
  data[i, ] <-
    data[i, ] %>%
    dplyr::group_by(.data$dataset_id) %>%
    dplyr::mutate(
      observation_id =
        paste(.data$taxon_name, .data$population_id, .data$individual_id, .data$temporal_context_id,
              .data$entity_type, .data$life_stage, .data$source_id, .data$entity_context_id,
              .data$basis_of_record, .data$collection_date, .data$original_name, sep = "-") %>%
        process_generate_id("", sort = TRUE)
    ) %>%
    dplyr::ungroup()

  ## Create repeat_measurements_id for datasets where there are multiple measurements per observation,
  #  such as response curve data (where an entity can be an individual, population, or taxon)

  if (!is.null(metadata[["dataset"]][["repeat_measurements_id"]])) {

    if (metadata[["dataset"]][["repeat_measurements_id"]] == TRUE) {

      i <- !is.na(data$value)
      data$repeat_measurements_id <- data$repeat_measurements_id %>% as.character()

      data[i, ] <-
        data[i, ] %>%
        dplyr::group_by(
          .data$dataset_id, .data$observation_id, .data$trait_name, .data$value_type,
          .data$method_id, .data$method_context_id
        ) %>%
        dplyr::mutate(
          repeat_measurements_id = dplyr::row_number() %>% process_generate_id("")
        ) %>%
        dplyr::ungroup()

    }

  }

  traits_table <- metadata[["traits"]] %>% util_traits_to_df()

  if (!is.null(traits_table[["repeat_measurements_id"]])) {

    to_add_id <- traits_table %>%
      dplyr::filter(.data$repeat_measurements_id == TRUE) %>%
      dplyr::pull(.data$trait_name)

    i <- !is.na(data$value) & data$trait_name %in% to_add_id &
      # To ensure `repeat_measurements_id`'s are only added to data where `repeat_measurements_id`
      # was specified as TRUE in the traits table (applicable to when a trait is entered twice,
      # one TRUE and one FALSE):
      (!is.na(data$repeat_measurements_id) & data$repeat_measurements_id == TRUE)

    data[i, ] <-
      data[i, ] %>%
      dplyr::group_by(
        .data$dataset_id, .data$observation_id, .data$trait_name, .data$value_type,
        .data$method_id, .data$method_context_id
      ) %>%
      dplyr::mutate(
        repeat_measurements_id = dplyr::row_number() %>% process_generate_id("")
      ) %>%
      dplyr::ungroup()

  }

  data %>% dplyr::select(-dplyr::all_of(c("check_for_ind")))

}

#' Function to generate sequence of integer ids from vector of names

#' Determines number of 00s needed based on number of records
#' @param x Vector of text to convert
#' @param prefix Text to put before id integer
#' @param sort Logical to indicate whether x should be sorted before ids are generated
#' @return Vector of ids

process_generate_id <- function(x, prefix, sort = FALSE) {

  make_id_segment <- function(n, prefix) {
    sprintf(paste0("%s%0", max(2, ceiling(log10(n))), "d"), prefix, seq_len(n))
  }

  d <- x %>%
    unique() %>%
    subset(., !is.na(.))

  if (sort) d <- util_sort_locale_independent(d)

  id <- make_id_segment(length(d), prefix)

  id[match(x, d)]
}

#' Generate ids within groups
#'
#' Gives the same result as calling `process_generate_id(x, prefix)` on each
#' group's values of `x` separately: within a group, the distinct non-`NA`
#' values are numbered in order of first appearance and padded to the width
#' `process_generate_id()` gives that group's count. Done for all groups at
#' once, so the cost follows the number of rows, not the number of groups.
#'
#' @param x Vector of values to number
#' @param groups Data frame of grouping columns, one row per element of `x`
#' @param prefix Text to put before each id
#' @return Character vector of ids, `NA` where `x` is `NA`
#' @noRd
process_generate_id_by_group <- function(x, groups, prefix = "") {

  out <- rep(NA_character_, length(x))
  ok <- !is.na(x)
  if (!any(ok)) return(out)

  group <- vctrs::vec_group_id(groups)[ok]
  # Each distinct (group, value) pair, numbered in order of first appearance
  pair <- vctrs::vec_group_id(vctrs::data_frame(group = group, x = x[ok]))
  pair_group <- group[!duplicated(pair)]

  # A pair's position among its group's pairs, keeping their order
  o <- order(pair_group, method = "radix")
  rank <- integer(length(pair_group))
  rank[o] <- sequence(rle(pair_group[o])$lengths)

  # Padding as `process_generate_id()` sets it, from the group's count
  n <- tabulate(pair_group)
  width <- as.integer(pmax(2, ceiling(log10(n[group]))))

  out[ok] <- sprintf("%s%0*d", prefix, width, rank[pair])
  out
}

#' Function to generate sequence of integer ids for methods
#' @param metadata_traits the traits section of the metadata
#' @return Tibble with traits, methods, and method_id
#' @importFrom rlang .data
process_generate_method_ids <- function(metadata_traits) {
  metadata_traits %>%
    util_traits_to_df() %>%
    dplyr::filter(!is.na(.data$trait_name)) %>%
    dplyr::select(dplyr::all_of(c("trait_name", "methods"))) %>%
    dplyr::distinct() %>%
    # Group by traits to generate ids
    # This handles instances where multiple methods used for a single trait within a dataset
    dplyr::group_by(.data$trait_name) %>%
    dplyr::mutate(method_id = process_generate_id(.data$methods, "")) %>%
    dplyr::ungroup()
}


#' Format context data from list to tibble
#'
#' Format context data read in from the `metadata.yml` file. Converts from list to tibble.
#'
#' @param my_list List of input information
#' @param dataset_id Identifier for a particular study in the AusTraits database
#' @param traits Table of trait data (for this function, just the data.csv file with custom_R_code applied)
#' @param metadata_traits The `traits` section of `metadata.yml`, as a list. Supplies the
#' context values for a context whose `var_in` names a field set literally on the trait
#' entries rather than a column of `data.csv`.
#' @return Tibble with context details if available
#' @importFrom rlang .data
#'
#' @examples
#' \dontrun{
#' process_format_contexts(read_metadata("data/Apgaua_2017/metadata.yml")$context, dataset_id, traits)
#' }
process_format_contexts <- function(my_list, dataset_id, traits, metadata_traits = NULL) {

  # A context `var_in` is legitimately satisfied either by a column of `data.csv` or by a
  # field set literally on the `traits` entries of `metadata.yml` -- `process_parse_data()`
  # accepts both. Only the first could supply the values when `values` is omitted, so the
  # second route died in the `left_join` below with an unrelated-looking rlang error (#268).
  trait_entries <- util_traits_to_df(metadata_traits)

  if (!is.data.frame(trait_entries)) {
    trait_entries <- tibble::tibble()
  } else if ("trait_name" %in% names(trait_entries)) {
    # Entries without a `trait_name` are dropped from the build, so the values they
    # declare must not become context values either
    trait_entries <- trait_entries %>% dplyr::filter(!is.na(.data$trait_name))
  }

  # The values a trait-entry field takes, read the way `process_parse_data()` reads it:
  # a value naming a column of `data.csv` stands for that column's contents, anything
  # else is the literal itself
  values_from_trait_entries <- function(field) {
    unique(stats::na.omit(trait_entries[[field]])) %>%
      util_resolve_trait_field_values(traits)
  }

  process_content_worker <- function(x, id, traits) {

    vars <- c(
      "dataset_id", "context_property", "category", "var_in",
      "find", "value", "description"
    )

    out <-
      tibble::tibble(
        context_property = x$context_property,
        category = x$category,
        var_in = x$var_in,
        traits.use::convert_list_to_df2(x$values)
      ) %>%
      dplyr::mutate(dataset_id = dataset_id) %>%
      dplyr::select(dplyr::any_of(vars))

    ## If the field `description` is missing from metadata[["contexts"]] for the specific
    # context property, create a column now
    if (!"description" %in% names(out)) {
      out[["description"]] <- NA_character_
    }

    ## If the fields `find` and `value` are both missing from metadata[["contexts"]] for
    # the specific context property create them
    ## They are both the unique set of values in the column in the data.csv file
    if (all(!c("find", "value") %in% names(out))) {
      # With neither `find` nor `value` given, the values can only be read off whatever
      # `var_in` names. If it names nothing the left_join below returns zero rows and the
      # context vanishes without a word, so say so instead (#247).
      var_in <- if (is.null(out[["var_in"]])) NA_character_ else out[["var_in"]][1]

      from_data <- !is.na(var_in) && !is.null(traits[[var_in]])
      from_trait_entries <- !is.na(var_in) && var_in %in% names(trait_entries)

      if (!from_data && !from_trait_entries) {
        stop(
          sprintf(
            paste0(
              "Dataset %s: context_property '%s' gives no `values`, so its context values can only\n",
              "  be read off whatever `var_in` names, and `var_in: %s` names neither a column of\n",
              "  `data.csv` (after `custom_R_code` has run) nor a field on the `traits` entries of\n",
              "  `metadata.yml`.\n",
              "  Either fix the name or list the context `values` in `metadata.yml`.\n",
              "  Columns in the data: %s\n",
              "  Fields on the `traits` entries: %s"
            ),
            id,
            ifelse(is.null(x$context_property), "(unnamed)", as.character(x$context_property)[1]),
            var_in,
            paste(names(traits), collapse = ", "),
            paste(names(trait_entries), collapse = ", ")
          ),
          call. = FALSE
        )
      }

      values <-
        if (from_data) unique(traits[[var_in]]) else values_from_trait_entries(var_in)

      out <- out %>%
        # The following line shouldn't be needed, as we tested this was missing for the if statement above
        dplyr::select(-any_of(c("value"))) %>%
        dplyr::left_join(
          by = "var_in",
          tibble::tibble(
            var_in = var_in,
            value = values
          ) %>%
        dplyr::filter(!is.na(.data$value))
        ) %>%
        dplyr::mutate(find = .data$value)
    }

    if ("find" %in% names(out)) {
      out <- out %>%
        dplyr::mutate(find = ifelse(is.na(.data$find), .data$value, .data$find))
    } else {
      out <- out %>%
        dplyr::mutate(find = .data$value)
    }
    # Ensure character types
    out %>%
      dplyr::mutate(dplyr::across(dplyr::all_of(c("find", "value")), as.character))
  }

  if (!is.na(my_list[1])) {

    contexts <-
      my_list %>%
      purrr::map_df(process_content_worker, dataset_id, traits)

  } else {
    contexts <-
      tibble::tibble(dataset_id = character(), var_in = character())
  }

  contexts <- contexts %>% dplyr::select(dplyr::any_of(
    c("dataset_id", "context_property", "category", "value", "description", "find", "var_in")))

  contexts
}

process_create_context_ids <- function(data, contexts) {

  # Select context_cols
  tmp <- contexts %>%
    dplyr::select(dplyr::all_of(c("context_property", "var_in"))) %>%
    dplyr::distinct()

  # Extract context columns
  context_cols <- data %>%
    dplyr::select(dplyr::any_of(tmp$var_in)) %>%
    dplyr::mutate(dplyr::across(everything(), as.character))
  names(context_cols) <- tmp$context_property

  # Find and replace values for each context property
  for (v in unique(contexts$context_property)) {

    ## First filter to each property
    xx <- contexts %>%
      dplyr::filter(.data$context_property == v)
    ## Create named vector
    xxx <- stats::setNames(xx$value, xx$find)
    ## Use named vector for find and value
    context_cols[[v]] <- xxx[context_cols[[v]]]

  }
  # `group_by` category and create ids
  tmp <-
    contexts %>%
    dplyr::select(dplyr::all_of(c("context_property", "category", "value"))) %>%
    dplyr::distinct()

  categories <-
    c("plot_context", "treatment_context", "entity_context",
      "temporal_context", "method_context") %>%
    subset(., . %in% tmp$category)

  ids <- dplyr::tibble(.rows = nrow(context_cols))

  id_link <- list()

  for (w in categories) {
    xx <- contexts %>%
      dplyr::filter(.data$category == w)

    vars <- unique(xx[["context_property"]])

    make_id <- function(x) {
      sprintf(paste0("%0", max(2, ceiling(log10(x)), na.rm = TRUE), "d"), x)
    }
    # Below, unite function turns NAs into text, we need to convert back
    # Need to modify structure of NA, depending on the number of
    # variables in vars so two NAs will be NA_NA
    # only treat rows where everything is NA as NA
    NAs <- paste(rep("NA", length(vars)), collapse = "_")

    xxx <-
      context_cols %>%
      dplyr::select(dplyr::all_of(vars)) %>%
      tidyr::unite("combined", remove = FALSE) %>%
      dplyr::mutate(
        combined = ifelse(.data$combined == NAs, NA, .data$combined),
        id = ifelse(!is.na(.data$combined), .data$combined %>%
          util_index_locale_independent() %>% make_id(), NA)
      ) %>%
      dplyr::select(-dplyr::all_of(c("combined")))

    ## Store ids
    ids[[paste0(w, "_id")]] <- xxx[["id"]]

    ## Create link values
    for (v in vars) {
      id_link[[v]] <-
        xxx %>%
        dplyr::rename(dplyr::all_of(c("value" = v))) %>%
        dplyr::select(dplyr::all_of(c("value", "id"))) %>%
        dplyr::filter(!is.na(.data$id)) %>%
        dplyr::distinct() %>%
        util_df_convert_character() %>%
        dplyr::group_by(.data$value) %>%
        dplyr::summarise(
          context_property = v,
          category = w,
          link_id = paste0(w, "_id"),
          link_vals = paste(.data$id, collapse = ", ")
        )
    }
  }

  contexts_finished <-
    contexts %>%
    dplyr::filter(!is.na(.data$value)) %>%
    dplyr::left_join(
      id_link %>% dplyr::bind_rows(),
      by = c("context_property", "category", "value")
    ) %>%
    dplyr::distinct(dplyr::across(-dplyr::any_of("find")))

  list(
    contexts = contexts_finished %>% util_df_convert_character(),
    ids = ids %>% util_df_convert_character()
  )
}

#' Format location data as a tibble
#'
#' Format location data read in from the `metadata.yml` file, in either of the
#' two forms [read_metadata()] returns it: the list of locations given by an
#' inline `locations:` block, or the data frame read from the csv file a
#' `locations: locations.csv` entry names.
#'
#' @param my_list List of input information, or a data frame with a
#'  `location_name` column and one further column per location property
#' @param dataset_id Identifier for a particular study in the AusTraits database
#' @param schema Schema for traits.build
#'
#' @return Tibble with location details if available
#' @importFrom rlang .data
#' @importFrom dplyr select mutate filter arrange distinct case_when full_join everything any_of bind_cols
#' @importFrom tidyr pivot_longer

#'
#' @examples
#' \dontrun{
#' process_format_locations(read_metadata("data/Falster_2003/metadata.yml")$locations, "Falster_2003")
#' }
process_format_locations <- function(my_list, dataset_id, schema) {

  location_columns <-
    names(schema[["database"]][["elements"]][["locations"]][["elements"]])

  empty_locations <- function() {
    tibble::tibble() %>%
      process_add_all_columns(location_columns, add_error_column = FALSE)
  }

  if (is.data.frame(my_list)) {

    # Locations read from a separate csv file, one column per property
    if (nrow(my_list) == 0 || ncol(my_list) < 2) return(empty_locations())

    long <-
      my_list %>%
      util_df_convert_character() %>%
      tidyr::pivot_longer(
        -dplyr::all_of("location_name"),
        names_to = "location_property",
        values_to = "value"
      ) %>%
      # An empty cell means this location does not record the property, so it
      # gets no row -- as it would have no entry in an inline `locations:`
      # block. `.na` is the same "recorded, but unknown" it means in the yaml,
      # and keeps its row
      dplyr::filter(!is.na(.data$value), .data$value != "") %>%
      dplyr::mutate(
        value = dplyr::if_else(.data$value == ".na", NA_character_, .data$value)
      )

  } else {

    # Default, if length 1 then it's an "na"
    if (length(unlist(my_list)) == 1) return(empty_locations())

    long <-
      my_list %>%
      lapply(lapply, as.character) %>%
      purrr::map_df(traits.use::convert_list_to_df1, .id = "name") %>%
      dplyr::rename(
        dplyr::all_of(c("location_property" = "key", "location_name" = "name"))
      )
  }

  out <-
    long %>%
    dplyr::mutate(dataset_id = dataset_id) %>%
    process_add_all_columns(location_columns, add_error_column = FALSE) %>%
    dplyr::group_by(.data$dataset_id) %>%
    dplyr::mutate(
      location_id = process_generate_id(.data$location_name, "", sort = TRUE)
    ) %>%
    dplyr::ungroup() %>%
    # Reorder so type, description come first, if present
    dplyr::mutate(
      i = dplyr::case_when(
        .data$location_property == "description" ~ 1,
        .data$location_property == "latitude (deg)" ~ 2,
        .data$location_property == "longitude (deg)" ~ 3,
        TRUE ~ 4)
    ) %>%
    dplyr::arrange(.data$location_id, .data$location_name, .data$i, .data$location_property) %>%
    dplyr::select(-dplyr::all_of(c("i")))

  out
}

# The fields of the traits table a location can set for the records measured
# there, read from its location properties of the same name
location_metadata_fields <- c(
  "basis_of_record", "life_stage", "collection_date", "measurement_remarks", "entity_type"
)

#' Name of the temporary column marking values set by a trait's own metadata
#'
#' [process_parse_data()] sets this column to `TRUE` on the records of a trait
#' whose entry in `metadata$traits` sets `field`, and
#' `process_add_location_metadata()` reads and then drops it. A caller that
#' narrows the parsed table's columns in between, as
#' [process_add_all_columns()] does, must keep these.
#'
#' @param field Character vector of field names, from `location_metadata_fields`
#' @return Character vector of column names
#' @noRd
process_trait_level_column <- function(field) {
  paste0(".trait_level_", field)
}

#' Add location-level metadata to the traits table
#'
#' Joins each record's `location_id`, then fills the fields named in
#' `location_metadata_fields` from the properties of the record's location.
#' Both [dataset_process()] and [dataset_test()] call this, so the two always
#' agree.
#'
#' For each record, a value set on the trait's own entry in the `traits` block
#' of `metadata.yml` beats the location's value, which in turn beats a value
#' from the `dataset` block. This holds whether the trait entry gives a fixed
#' value or names a column of `data.csv`. Where the trait entry names a column
#' whose cell is empty for a record, the location's value fills it (#60).
#' [process_parse_data()] marks the records whose value came from the trait
#' entry, in the temporary columns `process_trait_level_column()` names, and
#' this function drops them, whether or not the dataset has locations.
#'
#' A record whose `entity_type` is `species` gets no `location_id`, so it takes
#' nothing from a location. That is decided before the merge, from the
#' `entity_type` the trait and dataset levels gave it, so a location-level
#' `entity_type` does not change which records are linked to the location. A
#' record with no `entity_type` keeps its `location_id`, and like any other
#' empty cell, its `entity_type` is filled from the location if the location
#' sets one.
#'
#' @param traits Traits table returned by [process_parse_data()], with the
#'   columns of the schema's traits table added
#' @param locations Locations table returned by [process_format_locations()]
#'
#' @return `traits`, with `location_id` set and location-level values filled in
#' @importFrom rlang .data
#' @noRd
process_add_location_metadata <- function(traits, locations) {

  if (nrow(locations) > 0) {
    # Replace the `location_id` placeholder with the location's id
    traits <-
      traits %>%
      dplyr::select(-dplyr::all_of(c("location_id"))) %>%
      dplyr::left_join(
        by = c("location_name"),
        locations %>% dplyr::select(dplyr::all_of(c("location_name", "location_id"))) %>% dplyr::distinct()
      ) %>%
      dplyr::mutate(
        # Only a species-level record is unlinked; one with no `entity_type` is
        # still measured at its location
        location_id = ifelse(.data$entity_type %in% "species", NA_character_, .data$location_id)
      )

    for (v in location_metadata_fields) {
      if (v %in% unique(locations$location_property)) {
        traits_tmp <- traits %>%
          dplyr::left_join(
            by = "location_id",
            locations %>%
              tidyr::pivot_wider(names_from = "location_property", values_from = "value") %>%
              dplyr::mutate(col_tmp = .data[[v]]) %>%
              dplyr::select(dplyr::any_of(c("location_id", "col_tmp"))) %>%
              stats::na.omit()
          )

        # Keep a value the trait entry set; a trait-level column's empty cell is
        # not a value, so the location fills it. A cell `custom_R_code` left as
        # "" is as empty as one `read_csv()` read as `NA`
        trait_level <- traits[[process_trait_level_column(v)]]
        if (is.null(trait_level)) trait_level <- FALSE
        trait_value <- as.character(traits[[v]])
        keep_trait_value <- trait_level %in% TRUE & !is.na(trait_value) & trait_value != ""

        use_location <- !is.na(traits_tmp[["col_tmp"]]) & !keep_trait_value
        traits[[v]] <- ifelse(use_location, traits_tmp[["col_tmp"]], traits[[v]])
      }
    }
  }

  traits %>% dplyr::select(-dplyr::any_of(process_trait_level_column(location_metadata_fields)))
}

#' Flag any unrecognised traits
#'
#' Flag any unrecognised traits, as defined in the `traits.yml` file.
#'
#' @param data Tibble or dataframe containing the study data
#' @param definitions Definitions read in from the `traits.yml` file in the config folder
#'
#' @importFrom rlang .data
#' @return Tibble with unrecognised traits flagged in the "error" column
process_flag_unsupported_traits <- function(data, definitions) {

  # Create error column if not already present
  # Necessary for this function and not the other `process_flag_...` functions as
  # this is run first during `dataset_process()`
  if (is.null(data[["error"]]))
    data[["error"]] <- NA_character_

  # Exclude traits not in definitions
  i <- data$trait_name %in% names(definitions)

  data %>%
    dplyr::mutate(error = ifelse(!i, "Trait name not in trait dictionary", .data$error))

}

#' Flag any excluded observations
#'
#' Checks the metadata yaml file for any excluded observations. If there are none,
#' returns the original data. If there are excluded observations returns the mutated data
#' with excluded observations flagged in a new column.
#'
#' @param data Tibble or dataframe containing the study data
#' @param metadata Yaml file with metadata
#'
#' @importFrom stringr str_squish
#' @importFrom rlang .data
#' @return Dataframe with flagged excluded observations if there are any
process_flag_excluded_observations <- function(data, metadata) {

  if (length(metadata$exclude_observations) == 1 && is.na(metadata$exclude_observations)) return(data)

  fix <-
    metadata$exclude_observations %>%
    traits.use::convert_list_to_df2() %>%
    tidyr::separate_longer_delim("find", delim = ", ") %>%
    dplyr::mutate(find = str_squish(.data$find))

  if (nrow(fix) == 0) return(data)

  fix <- split(fix, fix$variable)

  traits <- metadata$traits %>% util_traits_to_df()

  for (v in names(fix))

    if (v %in% traits$trait_name) {
      data <- data %>%
        dplyr::mutate(
          error = ifelse(
            .data$trait_name == v & .data$value %in% fix[[v]]$find,
            "Observation excluded in metadata",
            .data$error))
    } else {
      data <- data %>%
        dplyr::mutate(
          error = ifelse(
            .data[[v]] %in% fix[[v]]$find,
            "Observation excluded in metadata",
            .data$error))
    }

  data
}

#' Check values in a vector do not contain disallowed characters
#'
#' `util_check_disallowed_chars` checks if values in a vector do not contain disallowed characters,
#' i.e. values outside of ASCII.
#'
#' @param object Vector
#'
#' @return Vector of logical values
util_check_disallowed_chars <- function(object) {

  # A character is disallowed when one of its bytes is `0x7F` or above, which
  # for text can be found for the whole vector at once
  if (is.character(object) && length(object) > 0) {
    disallowed <- stringi::stri_enc_isascii(object) %in% FALSE |
      grepl("\177", object, fixed = TRUE, useBytes = TRUE)
    names(disallowed) <- names(object)
    return(disallowed)
  }

  f <- function(x) {

      i <- charToRaw(x)
      # Allow all ascii text
      is_ascii <- i < 0x7F
      !(is_ascii)

  }

  disallowed <- object %>% lapply(f)

  disallowed %>% lapply(any) %>% unlist()

}

#' Flag values with unsupported characters
#'
#' Disallowed characters are flagged as errors, including for numeric traits, prior to
#' unit conversions to avoid their conversion to NAs during the unit conversion process.
#'
#' @param data Tibble or dataframe containing the study data
#'
#' @importFrom rlang .data
#' @return Tibble with flagged values containing unsupported characters
process_flag_unsupported_characters <- function(data) {

  data <- data %>%
    dplyr::mutate(
      error = ifelse(is.na(.data$error) & util_check_disallowed_chars(.data$value),
      "Value contains unsupported characters", .data$error)
    )
  data

}

#' Check values in one vector against values in another vector
#'
#' `util_check_all_values_in` checks if values in vector x are in y. Values in x may
#' contain multiple values separated by `sep` so these are split first using `str_split`.
#'
#' @param x Vector
#' @param y Vector
#' @param sep Amount of space separating values to be split, default = " " (a single space)
#'
#' @return Vector of logical values
util_check_all_values_in <- function(x, y, sep = " ") {
  x %>% stringr::str_split(sep) %>% sapply(function(xi) all(xi %in% y))
}

#' Extract the synonyms declared in a trait value's description
#'
#' A categorical trait value's description may list synonyms using the convention
#' `(Synonyms, first, second)`. Shared by `process_replace_synonyms()` (which applies
#' these as database-wide replacements) and `test_dataset()`'s check that a dataset's
#' `substitutions` `replace` values are legitimate trait terms -- canonical or synonym.
#'
#' @param description Character scalar, a trait value's description text
#'
#' @return Character vector of lower-cased, trimmed synonyms; `character(0)` if the
#'   description declares none
util_extract_synonyms <- function(description) {
  # A description carrying no `(Synonyms, ...)` at all yields a zero-length/NA
  # extract, so test for that before splitting
  synonyms <- stringr::str_extract(description, "(?<=\\(Synonyms,)[^)]+")
  if (length(synonyms) != 1 || is.na(synonyms)) {
    return(character(0))
  }
  stringr::str_split(synonyms, "[,;]")[[1]] %>%
    stringr::str_trim() %>%
    tolower()
}

#' Format BibEntry using RefManageR
#'
#' Format BibEntry object according to desired style using RefManageR
#'
#' @param bib BibEntry object
#' @param .opts List of parameters for formatting style
#'
#' @importFrom rlang .data
#' @return Character string of formatted reference
bib_print <- function(bib, .opts = list(first.inits = TRUE, max.names = 1000, style = "markdown")) {

  format.BibEntry <- utils::getFromNamespace("format.BibEntry", "RefManageR")
  # Set format
  oldopts <- RefManageR::BibOptions(.opts)
  on.exit(RefManageR::BibOptions(oldopts))

  # RefManageR quotes titles with `dQuote()`, which honours `useFancyQuotes`.
  # That option defaults to TRUE, so a plain `Rscript` build renders titles with
  # curly quotes while testthat (which forces it FALSE) renders straight ones.
  # Pin it so citations do not depend on how the build was launched.
  oldquotes <- options(useFancyQuotes = FALSE)
  on.exit(options(oldquotes), add = TRUE)

  bib %>%
    format.BibEntry(.sort = FALSE) %>%
    # HACK: remove some of formatting introduced in line above
    # would be nicer if we could apply csl style
    gsub("[] ", "", ., fixed = TRUE) %>%
    gsub("\\n", " ", .) %>%
    gsub("  ", " ", .) %>%
    gsub("DOI:", " doi: ", ., fixed = TRUE) %>%
    gsub("URL:", " url: ", ., fixed = TRUE) %>%
    # Normalise page-range dashes to a plain hyphen so output is stable across
    # RefManageR versions (newer versions render page ranges with an en-dash)
    gsub("(pp?\\. \\d+)[\u2013\u2014](\\d+)", "\\1-\\2", .) %>%
    ifelse(tolower(bib$bibtype) == "article",  gsub("In:", " ", .), .)
}

#' Convert a list of elements into a BibEntry object
#'
#' @param ref List of elements for a reference
#'
#' @return BibEntry object
util_list_to_bib <- function(ref) {
  if (is.null(ref)) return(NULL)

  if (is.na(ref[1])) return(NULL)


  # Replace ',' with 'and' to get correct handling of authors
  ref$author <- gsub(",", " and ", ref$author)

  # Ensures capitalisation of title retained as is
  if (!is.null(ref$title))
    ref$title <- sprintf("{%s}", ref$title)

  RefManageR::as.BibEntry(ref)
}

#' Flag disallowed trait values and disallowed characters
#'
#' Flags trait values that do not suit the trait's `type` in the `traits.yml` file:
#' a `categorical` value using a term not on the trait's list of allowed values, a
#' `monthly_presence` value that is not twelve `y`s and `n`s, and a `numeric` value that
#' cannot convert to numeric. A `text` value is not checked here.
#' NA values are flagged as errors.
#'
#'
#' @param data Tibble or dataframe containing the study data
#' @param definitions Definitions read in from the `traits.yml` file in the config folder
#'
#' @importFrom rlang .data
#' @return Tibble with flagged values that are unsupported categorical trait values, invalid
#' monthly_presence values, missing values or numeric trait values that cannot be converted to numeric
process_flag_unsupported_values <- function(data, definitions) {

  # NA values
  data <- data %>%
    dplyr::mutate(
      error = ifelse(is.na(.data$value), "Missing value", .data$error),
      error = ifelse(is.na(.data$taxon_name), "Missing species name", .data$error),
    )

  # Only check traits not already flagged as errors
  traits <- data %>%
    dplyr::filter(is.na(.data$error)) %>% dplyr::pull(.data$trait_name) %>% unique()

  for (trait in traits) {

    # General categorical traits
    if (definitions[[trait]]$type == "categorical") {

      i <- is.na(data[["error"]]) &
           data[["trait_name"]] == trait &
           !is.null(definitions[[trait]]$allowed_values_levels) &
           !util_check_all_values_in(data$value, names(definitions[[trait]]$allowed_values_levels))
      data <- data %>%
        dplyr::mutate(error = ifelse(i, "Unsupported trait value", .data$error))
    }

    # Twelve `y`s and `n`s, one per month. Values have been lower-cased by now;
    # the pattern accepts either case. The two messages are those the rule gave
    # when it applied by name to `flowering_time` and `fruiting_time`.
    if (definitions[[trait]]$type == "monthly_presence") {

      ii <- data[["trait_name"]] == trait

      # Only Y,N
      i <- ii & is.na(data[["error"]]) & !grepl("^[YyNn]+$", data[["value"]])
      data <- data %>%
        dplyr::mutate(error = ifelse(i, "Time can only contain Y & Ns", .data$error))

      # Must be length 12
      i <- ii & is.na(data[["error"]]) & stringr::str_length(data[["value"]]) != 12
      data <- data %>%
        dplyr::mutate(error = ifelse(i, "Times must be length 12", .data$error))
    }

    # Test for numeric values that cannot convert to numeric
    if (definitions[[trait]]$type == "numeric") {

      x <- suppressWarnings(as.numeric(data[["value"]]))
      i <- is.na(data[["error"]]) &
            data[["trait_name"]] == trait &
            is.na(x) &
            !(
              data[["value_type"]] %in% c("range", "bin") &
              !(stringr::str_detect(data[["value"]], "([:digit:]+)//-//-([:digit:]+)"))
            )

      data <- data %>%
        dplyr::mutate(error = ifelse(i, "Value does not convert to numeric", .data$error))

    }
  }
  data
}

#' Flag values outside of allowable range
#'
#' Flags any numeric values that are outside the allowable range defined in the
#' `traits.yml` file.
#'
#' @param data Tibble or dataframe containing the study data
#' @param definitions Definitions read in from the `traits.yml` file in the config folder
#'
#' @importFrom rlang .data
#' @return Tibble with flagged values outside of allowable range
process_flag_out_of_range_values <- function(data, definitions) {

  # Only check traits not already flagged as errors
  traits <- data %>%
    dplyr::filter(is.na(.data$error)) %>% dplyr::pull(.data$trait_name) %>% unique()

  for (trait in traits) {
    if (definitions[[trait]]$type == "numeric") {

    x <- suppressWarnings(as.numeric(data[["value"]]))
    i <-  is.na(data[["error"]]) &
          data[["trait_name"]] == trait &
          !(data[["value_type"]] %in% c("range", "bin")) &
          (x < definitions[[trait]]$allowed_values_min | x > definitions[[trait]]$allowed_values_max)

    data <- data %>%
      dplyr::mutate(error = ifelse(i, "Value out of allowable range", .data$error))
    }
  }
data
}

#' Make unit conversion functions
#'
#' @param filename Name of file containing unit conversions
#'
#' @return List of conversion functions
#' @importFrom readr cols read_csv
#' @export
#'
#' @examples
#' \dontrun{
#' get_unit_conversions("config/unit_conversions.csv")
#' }
get_unit_conversions <- function(filename) {
  x <- read_csv(filename, col_types = cols(), progress = FALSE)

  # Make functions from text
  fs <- lapply(
    x[["function"]],
    function(x) {
      my_f <- function(x) {}
      body(my_f) <- parse(text = x)
      my_f
    })
  names(fs) <- process_unit_conversion_name(x[["unit_from"]], x[["unit_to"]])
  fs
}

#' Generate unit conversion name
#'
#' Creates the unit conversion name based on the original units and the units to be
#' converted to.
#'
#' @param from Character of original units
#' @param to Character of units to be converted to
#'
#' @return Character string containing the name what units are being converted to
process_unit_conversion_name <- function(from, to) {
  sprintf("%s-%s", from, to)
}

#' Convert units to desired type
#'
#' @param data Tibble or dataframe containing the study data
#' @param definitions Definitions read in from the `traits.yml` file in the config folder
#' @param unit_conversion_functions `unit_conversions.csv` file stored in the config folder
#'
#' @importFrom rlang .data
#' @return Tibble with converted units
process_convert_units <- function(data, definitions, unit_conversion_functions) {

  # List of original variable names
  vars <- names(data)

  # Look up ideal units, determine whether to convert
  data <- data %>%
    dplyr::mutate(
      i = match(.data$trait_name, names(definitions)),
      to = util_extract_list_element(.data$i, definitions, "units"),
      ucn = process_unit_conversion_name(.data$unit_in, .data$to),
      type = util_extract_list_element(.data$i, definitions, "type"),
      to_convert = ifelse(is.na(.data$error), (.data$type == "numeric" & .data$unit_in != .data$to), FALSE),
      # Only a numeric trait has units
      unit_in = ifelse(.data$type != "numeric", NA, .data$unit_in)
    )

  # Identify anything problematic in conversions and drop
  j <- is.na(data[["to_convert"]]) |
        data[["to_convert"]] & !data[["ucn"]] %in% names(unit_conversion_functions)

  data <- data %>%
    dplyr::mutate(
      error = ifelse(j, "Missing unit conversion", .data$error),
      to_convert = ifelse(j, FALSE, .data$to_convert)
    )

  f_standard <- function(value, name) {
    as.character(unit_conversion_functions[[name]](as.numeric(value)))
  }

  f_range_bin <- function(value, name) {
    stringr::str_split(value, "\\-\\-") %>%       # Split into parts
    purrr::map(f_standard, name) %>%              # Apply unit conversions to each
    purrr::map_chr(~paste(.x, collapse = "--"))   # Paste back together
  }

  # Split by unique unit conversions, to allow for as few calls as possible
  data <- data %>%
    dplyr::group_by(.data$ucn, .data$to_convert, .data$value_type) %>%
    dplyr::mutate(
      # Standard conversion
      value = ifelse(
        .data$to_convert == TRUE &                    # Value requires conversion
          !.data$value_type %in% c("bin", "range") &  # `value_type` not a bin or range; those are converted below
          !is.na(.data$value),                        # Value not NA - the full matrix from data.csv file is still in data table
          f_standard(.data$value, .data$ucn[1]),      # Convert value to appropriate units
          .data$value),                               # If conditions not met, keep original value
      # Value is a range or bin
      value = ifelse(
        .data$to_convert == TRUE &                    # Value requires conversion
          .data$value_type %in% c("bin", "range") &   # `value_type` is a bin or range
          !is.na(.data$value),                        # Value not NA - the full matrix from data.csv file is still in data table
          f_range_bin(.data$value, .data$ucn[1]),     # Convert value to appropriate units
          .data$value),                               # If conditions not met, keep original value
      unit = ifelse(.data$to_convert, .data$to, .data$unit_in)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(dplyr::any_of(vars))
}

#' Add or remove columns of data
#'
#' Add or remove columns of data as needed so that all datasets
#' have the same columns. Also adds in an error column.
#'
#' @param data Dataframe containing study data read in as a csv file
#' @param vars Vector of variable columns names to be included in the final formatted tibble
#' @param add_error_column Adds an extra column called error if TRUE
#'
#' @return Tibble with the correct selection of columns including an error column
#' @importFrom rlang :=
#' @importFrom dplyr select mutate filter arrange distinct any_of
process_add_all_columns <- function(data, vars, add_error_column = TRUE) {

  missing <- setdiff(vars, names(data))

  for (v in missing)
    data <- data %>%
      dplyr::mutate(!!v := NA_character_)

   data <- data %>%
     dplyr::select(dplyr::any_of(vars))

  if (add_error_column) {
    data <- data %>%
      dplyr::mutate(error = NA_character_)
  }

  data
}

#' Process a single dataset
#'
#' Process a single dataset with `dataset_id` using the associated `data.csv` and
#' `metadata.yml` files. Adds a unique observation id for each row of observation,
#' trait names are formatted using AusTraits accepted names and trait substitutions
#' are added. `parse data` is used in the core workflow pipeline (i.e. in `load study`).
#'
#' @param data Tibble or dataframe containing the study data
#' @param dataset_id Identifier for a particular study in the AusTraits database
#' @param metadata Yaml file with metadata
#' @param contexts Dataframe of contexts for this study
#' @param schema Schema for traits.build
#' @param identifiers Dataframe of identifiers for this study, as returned by
#' [process_format_identifiers()]. Its `var_in` column names the columns of
#' `data` holding identifier values, which are carried through so they can be
#' split into the identifiers table once `observation_id` is set.
#' @param definitions Trait definitions for this dataset -- the `elements` of the
#' `traits.yml` schema, keyed by `trait_name`, as returned by [dataset_configure()].
#' Used to apply database-wide trait value synonyms, and to keep the case of `text`
#' traits' values, which unlike all others are not lower-cased.
#' @param additional_fields Names of the database's own columns of the traits
#' table, from [util_additional_traits_table_fields()]. Each is read from the
#' `dataset` block or a trait's entry in `metadata$traits`, as a fixed value or
#' a column of `data`, as `measurement_remarks` is.
#' @return Tibble in long format with AusTraits formatted trait names, trait
#' substitutions and unique observation id added. For each location-level field
#' (such as `life_stage`) that a trait's entry in `metadata$traits` sets, a
#' temporary logical column `.trait_level_<field>` is `TRUE` on that trait's
#' records, so that the location's value does not replace the trait's. It is
#' dropped when location metadata is added, so a caller narrowing the columns
#' before then must keep it.
#' @importFrom dplyr select mutate filter arrange distinct case_when full_join everything any_of bind_cols
#' @importFrom rlang .data
process_parse_data <- function(data, dataset_id, metadata, contexts, schema, identifiers, definitions,
                               additional_fields = character()) {

  # Get config data for dataset
  data_is_long_format <- metadata[["dataset"]][["data_is_long_format"]]

  # Step 1a. Create dataframe with data for vars that we want to keep, and set to correct names
  var_in <- unlist(metadata[["dataset"]])
  i <- var_in %in% names(data)

  v <- stats::setNames(
    nm = c("entity_context_id", "plot_context_id", "treatment_context_id",
           "temporal_context_id", "method_context_id")
    )

  df <- data %>%
    # Next step selects and renames columns based on named vector
    dplyr::select(dplyr::any_of(c(var_in[i], v, contexts$var_in, identifiers$var_in))) %>% # Why select v? When would those ids ever be in the data?
    dplyr::mutate(dataset_id = dataset_id)

  # Step 1b. Import any values that aren't columns of data
  vars <- c("entity_type", "value_type", "basis_of_value",
            "replicates", "collection_date", "unit_in",
            "basis_of_record", "life_stage", "repeat_measurements_id",
            "measurement_remarks", "source_id", "methods", additional_fields)

  # Skip when every one of these vars is already a data column (binding a 0-row tibble would fail)
  constants <- metadata[["dataset"]][names(metadata[["dataset"]]) %in% vars[!vars %in% names(df)]]
  if (length(constants) > 0) {
    df <- df %>% dplyr::bind_cols(tibble::as_tibble(constants))
  }

  # MAKE PARSING_ID

  # This section makes a temporary `parsing_id`
  # that will be replaced by a collection of id's in the final traits table

  # It is required here to correctly connect rows of data as being collected
  # on the same individual or are part of the same observation

  if (!data_is_long_format) {

  # If an `individual_id` column IS read in through metadata$dataset,
  # it is used to correctly cluster and identify individuals

  # For a file where `individual_id` is specified in the metadata,
  # if there are rows of data where the `individual_id` is NA,
  # these are filled in with the row_number(),
  # just as would occur if no `individual_id` column is specified

      if (!is.null(df[["individual_id"]])) {

        df[["parsing_id"]] <- df[["individual_id"]]
        prefix <- dataset_id

        df <- df %>%
          dplyr::mutate(
            parsing_id = ifelse(
              is.na(.data$parsing_id),
              paste("temp", dplyr::row_number(), sep = "_"),
              .data$parsing_id) %>% as.character() %>% process_generate_id(prefix)
          )

      # If an `individual_id` column IS NOT read in through metadata$dataset,
      # row_numbers are assumed to represent unique `entities`
      # and `parsing_id` values are based on row numbers

      } else {

        df <- df %>%
          dplyr::mutate(
            row_numbers = dplyr::row_number(),
            parsing_id = process_generate_id(.data$row_numbers, dataset_id)
          )
      }

  } else {

    # For long datasets, create unique identifier from taxon_name, location, and individual_id (if specified)

    df[["parsing_id_tmp"]] <- gsub(" ", "-", df[["taxon_name"]])

    if (!is.null(df[["location_name"]][1]))
      df[["parsing_id_tmp"]] <- paste0(df[["parsing_id_tmp"]], "_", df[["location_name"]])

    if (!is.null(df[["individual_id"]])) {
      df[["parsing_id_tmp"]] <- paste0(df[["parsing_id_tmp"]], "_", df[["individual_id"]])
    }

    prefix <- dataset_id

    df <- df %>%
      dplyr::mutate(
        parsing_id = .data$parsing_id_tmp %>% as.character() %>% process_generate_id(prefix)
        ) %>%
        dplyr::select(-dplyr::all_of(c("parsing_id_tmp")))
  }


  df <- df %>%
    dplyr::mutate(
      parsing_id = as.character(.data$parsing_id)
    )


  # Step 2. Add trait information, with correct names
  traits_table <-
    metadata[["traits"]] %>%
    util_traits_to_df()

  # Each entry's `omit_values`, aligned with the rows of `traits_table`
  omit_values <- process_omit_values_by_entry(metadata[["traits"]], traits_table, dataset_id)

  # Remove any rows without a matching trait record
  has_trait_name <- !is.na(traits_table[["trait_name"]])
  traits_table <- traits_table %>% dplyr::filter(.env$has_trait_name)
  omit_values <- omit_values[has_trait_name]

  # Check that the trait names as specified in config actually exist in data
  # If not then we need to stop and fix this problem
  # NOTE - only need to do this step for wide (non-vertical) data
  if (data_is_long_format == FALSE && any(!traits_table[["var_in"]] %in% colnames(data))) {
    stop(paste(dataset_id, ": missing traits: ", setdiff(traits_table[["var_in"]], colnames(data))))
  }

  # A context `var_in` naming nothing at all used to survive this far: the
  # `any_of()` in `process_create_context_ids()` simply returned fewer columns,
  # and the build aborted deep inside that loop with `Assigned data
  # `xxx[context_cols[[v]]]` must be compatible with existing data`, naming
  # neither the dataset, nor the context, nor the missing column (#247).
  #
  # A `var_in` is legitimately satisfied two ways, so both are accepted here:
  #   1. a column of `data.csv` -- checked against `data` rather than the raw
  #      header because `custom_R_code` has already run, and
  #   2. a field declared on the `traits` entries of `metadata.yml`, which
  #      `vars_to_check` below turns into a column of `out`. 35 contexts across
  #      32 datasets in `austraits.build` use this (`var_in: method_context` and
  #      friends) and name no csv column at all.
  # Checked against `data` rather than the already-narrowed `df`: `df` selects
  # `contexts$var_in`, so a mistyped name drops the column it meant to name and
  # the intended spelling would be missing from the message's candidate list.
  context_var_in <- unique(contexts$var_in)
  missing_var_in <- setdiff(
    context_var_in[!is.na(context_var_in)],
    c(names(data), names(traits_table))
  )

  if (length(missing_var_in) > 0) {
    stop(
      util_context_var_in_message(
        contexts, missing_var_in, names(data), names(traits_table)
      ),
      call. = FALSE
    )
  }

  vars_traits <- c(vars, unique(contexts$var_in))

  ## If needed, change from wide to long format

  if (!data_is_long_format) {

    # If the dataset is `wide` then process each variable in turn, to create the `long` dataset -
    # say the original dataset has 20 rows of data and 5 traits, then we will end up with 100 rows

    out <- list()
    for (i in seq_len(nrow(traits_table))) {
      # Create a temporary dataframe which is a copy of df
      # df is our data frame containing all the columns we want EXCEPT for the trait data itself
      out[[i]] <- df
      # To x we append columns of data for trait_name, unit and value (the latter is retrieved from the data)
      out[[i]][["trait_name"]] <- traits_table[["var_in"]][i]
      out[[i]][["value"]] <-
        data[[traits_table[["var_in"]][i]]] %>%
        process_omit_values(omit_values[[i]]) %>%
        as.character()

      # Pull in additional information for each trait as specified in traits part of metadata,
      # here represented as `traits_table`
      # Values in table can specify a column in the original data OR a value to use

      vars_to_check <- vars_traits[vars_traits %in% names(traits_table)]

      # For each column in traits_table
      for (v in vars_to_check) {

        not_allowed <- schema[[v]][["values"]] %>% names()

        # Get value
        value <- traits_table[i, v, drop = TRUE]

        # Check if it is a column in data or not and process accordingly
        if (!is.na(value)) {
          if (!is.null(data[[value]]) && !(value %in% not_allowed)) {
            out[[i]][[v]] <- data[[value]] %>% as.character()
          } else {
            out[[i]][[v]] <- value %>% as.character()
          }
          # Mark the value as the trait's own, so a location's does not
          # replace it; process_add_location_metadata() drops the mark
          if (v %in% location_metadata_fields) {
            out[[i]][[process_trait_level_column(v)]] <- TRUE
          }
        }
      }
    }

    # Convert replicates column to character type to allow `bind_rows`
    out <- out %>% purrr::map(~mutate(.x, dplyr::across(dplyr::any_of("replicates"), ~as.character(.x))))
    out <- dplyr::bind_rows(out)

  } else {

    out <- df %>% dplyr::filter(.data$trait_name %in% traits_table$var_in)

    # The value column is shared by every trait, so each entry's `omit_values`
    # applies only to the rows holding its trait
    for (i in which(!vapply(omit_values, is.null, logical(1)))) {
      j <- which(out[["trait_name"]] == traits_table[["var_in"]][i])
      out[["value"]][j] <- process_omit_values(out[["value"]][j], omit_values[[i]])
    }

    out[["value"]] <- out[["value"]] %>% as.character()

    # Pull in additional information for each trait as specified in traits part of metadata,
    # here represented as traits_table
    # Values in table can specify a column in the original data OR a value to use

    vars_to_check <- vars_traits[vars_traits %in% names(traits_table)]

    # For each column in traits_table
    for (i in seq_len(nrow(traits_table))) {

      for (v in vars_to_check) {

        not_allowed <- schema[[v]][["values"]] %>% names()
        value <- traits_table[i, v, drop = TRUE]

        if (!is.na(value)) {
          if (!is.null(data[[value]]) && !(value %in% not_allowed)) {
            out[[v]][out$trait_name == traits_table[["var_in"]][i]] <-
              # Subset column to where `trait_name` in the data table equals the current trait in the loop
              data[[value]][data[[metadata[["dataset"]][["trait_name"]]]] == traits_table[["var_in"]][i]] %>%
              as.character()
          } else {
            out[[v]][out$trait_name == traits_table[["var_in"]][i]] <- value %>% as.character()
          }
          # Mark the value as the trait's own, so a location's does not
          # replace it; process_add_location_metadata() drops the mark
          if (v %in% location_metadata_fields) {
            out[[process_trait_level_column(v)]][out$trait_name == traits_table[["var_in"]][i]] <- TRUE
          }
        }
      }
    }
  }

  # Ensure all lower case, except the values of `text` traits, which are
  # free text (a taxon name, say) and kept as written. `trait_name` still holds
  # each trait's `var_in` at this point.
  text_traits <- util_traits_of_type(definitions, "text")
  i <- !out[["trait_name"]] %in% traits_table[["var_in"]][traits_table[["trait_name"]] %in% text_traits]
  out[["value"]][i] <- tolower(out[["value"]][i])

  # Now create context ids
  if (nrow(contexts) == 0) {
    context_ids <-
      list(
        contexts = contexts,
        ids = tibble::tibble()
        )
    context_ids$contexts <- context_ids$contexts %>%
      dplyr::mutate(
        context_property = NA_character_,
        category = NA_character_,
        value = NA_character_,
        description = NA_character_,
        link_id = NA_character_,
        link_vals = NA_character_
      )

  # XXXX Why doesn't this work? process_add_all_columns(names(schema[["database"]][["elements"]][["contexts"]][["elements"]]))
  } else {
    context_ids <- process_create_context_ids(out, contexts)

    out <-
      dplyr::bind_cols(out, context_ids$ids) %>%
      dplyr::select(-any_of(unique(contexts$var_in)))
  }

  # Now process any name changes as per metadata[["traits"]]
  i <- match(out[["trait_name"]], traits_table[["var_in"]])
  if (length(i) > 0) {
    j <- !is.na(i)
    out[["trait_name"]][j] <- traits_table[["trait_name"]][i[j]]
  }

  # Implement any value changes as per substitutions
  if (!is.na(metadata[["substitutions"]][1])) {

    # A `text` trait's values keep their case, so its substitutions match it exactly
    substitutions_table <- traits.use::convert_list_to_df2(metadata[["substitutions"]]) %>%
      dplyr::mutate(
        find = ifelse(.data$trait_name %in% text_traits, .data$find, tolower(.data$find)),
        replace = ifelse(.data$trait_name %in% text_traits, .data$replace, tolower(.data$replace))
      )

    if (!"match" %in% names(substitutions_table)) {
      substitutions_table[["match"]] <- NA_character_
    }

    # `match: value` (the default, when `match` is unset) replaces a cell only when
    # the whole value equals `find` -- unchanged from previous behaviour.
    for (i in which(is.na(substitutions_table[["match"]]) | substitutions_table[["match"]] == "value")) {
      j <- which(
        out[["trait_name"]] == substitutions_table[["trait_name"]][i] &
        out[["value"]] == substitutions_table[["find"]][i]
      )

      if (length(j) > 0) {
        out[["value"]][j] <- substitutions_table[["replace"]][i]
      }

    }

    # `match: word` replaces `find` wherever it occurs as a whole word/phrase
    # within a multi-value cell, leaving the rest of the cell untouched -- see
    # process_word_replace(). Runs *after* the `match: value` loop above, so a
    # curated exact substitution for an idiosyncratic raw value (e.g. one that
    # folds a negation into itself, like `wings no wing` -> `wings none`) is fully
    # resolved before any word rule can partially rewrite it.
    out <- out %>%
      process_word_replace(substitutions_table %>% dplyr::filter(.data$match == "word"))
  }

  # Apply automatic trait value synonym replacements declared in `traits.yml`.
  # This runs *after* substitutions, so a dataset's own curated substitution always
  # wins over the database-wide synonym for the same value.
  out <- process_replace_synonyms(out, definitions)

  list(
    traits = out,
    context_ids = context_ids
  )
}


#' Treat a trait's declared `omit_values` as missing
#'
#' A `traits` entry in `metadata.yml` may list values in `omit_values` that the
#' contributor used to mean "no value", such as `0`, `-9999`, `"-"` or `"NaN"`.
#' Each is treated as missing for that trait, just as `custom_R_code: ~
#' na_if(.x, ...)` on the trait's column does: the value is dropped from the
#' compiled `traits` table and does not appear in `excluded_data`.
#'
#' Values are compared with the trait's column as `data.csv` was read (by
#' `readr::read_csv()`, with column types guessed) and `custom_R_code` left it,
#' the same comparison `dplyr::na_if()` makes, so replacing `na_if(.x, y)` with
#' `omit_values: y` builds an identical database:
#'
#' - In a numeric column, values are compared as numbers. `0` therefore also
#'   omits `0.0` and `0.00`, which `read_csv()` reads as the same number, and
#'   `-.inf` or `"-Inf"` omits `-Inf`.
#' - In any other column, values are compared as exact text, case and all,
#'   before the build lower-cases trait values. `0` does not omit `0.0` in a
#'   text column, and `"NaN"` does not omit `nan`. An unquoted number is
#'   compared as R writes the number YAML read, not as it is spelt in
#'   `metadata.yml`: `0.0` compares as `0`, `0.0001` as `1e-04` and
#'   `000000000000` as `0`. Quote it, as in `"0.0"`, to compare its spelling.
#'
#' In long-format data the value column is shared by every trait, so it is
#' numeric only when the values of every trait are numbers.
#'
#' Called from `process_parse_data()` after `custom_R_code` has run and before
#' `substitutions`, so a value can be omitted whether it is in `data.csv` or
#' produced by `custom_R_code`, and is never substituted first. The comparison
#' itself is `process_omit_values_match()`, which `dataset_test()` also uses to
#' report a value that matches nothing.
#'
#' @param x A trait's values, as a column of `data.csv` after `custom_R_code`
#' @param omit_values The trait entry's `omit_values`: a single string or
#'   number, or a list of them. `NULL` leaves `x` unchanged.
#'
#' @return `x`, of the same type, with matching values set to `NA`
#' @noRd
process_omit_values <- function(x, omit_values) {

  if (length(omit_values) == 0) {
    return(x)
  }

  x[process_omit_values_match(x, omit_values)$omit] <- NA
  x
}


#' Compare a trait's values with its `omit_values`
#'
#' The comparison `process_omit_values()` makes, described there: as numbers in
#' a numeric column, and otherwise as text, with a number written as R writes
#' it. A value that is not a number, such as `"-"`, matches nothing in a
#' numeric column.
#'
#' @inheritParams process_omit_values
#'
#' @return A list of
#'   - `omit`: for each element of `x`, whether it matches one of `omit_values`
#'   - `compared`: each of `omit_values` as compared, as text, so an unquoted
#'     `0.0` is `"0"`; a value that is not a number, compared with a numeric
#'     column, is given as written
#'   - `matched`: for each of `omit_values`, whether it matches some element of
#'     `x`
#' @noRd
process_omit_values_match <- function(x, omit_values) {

  omit_values <- as.list(omit_values)
  as_written <- vapply(omit_values, as.character, character(1))

  if (is.numeric(x)) {
    targets <- suppressWarnings(vapply(omit_values, as.numeric, numeric(1)))
    usable <- !is.na(targets) | is.nan(targets)
    compared <- ifelse(usable, as.character(targets), as_written)
    values <- x
  } else {
    targets <- as_written
    usable <- rep(TRUE, length(targets))
    compared <- targets
    values <- as.character(x)
  }

  list(
    omit = values %in% targets[usable],
    compared = compared,
    matched = usable & targets %in% values
  )
}


#' Read each `traits` entry's `omit_values`
#'
#' @param metadata_traits The `traits` section of `metadata.yml`, as a list
#' @param traits_table `metadata_traits` as returned by `util_traits_to_df()`
#' @param dataset_id Identifier of the dataset, for error messages
#'
#' @return A list with one element per row of `traits_table`: that entry's
#'   `omit_values`, or `NULL` where it has none
#' @noRd
process_omit_values_by_entry <- function(metadata_traits, traits_table, dataset_id) {

  if (!is.list(metadata_traits)) {
    return(list())
  }

  omit_values <- lapply(metadata_traits, function(entry) {
    if (is.list(entry)) entry[["omit_values"]] else NULL
  })
  declared <- !vapply(omit_values, is.null, logical(1))

  if (!any(declared)) {
    return(vector("list", nrow(traits_table)))
  }

  var_in <- vapply(metadata_traits, function(entry) {
    if (is.list(entry) && length(entry[["var_in"]]) == 1) as.character(entry[["var_in"]]) else NA_character_
  }, character(1))

  invalid <- declared & !vapply(omit_values, util_omit_values_valid, logical(1))
  if (any(invalid)) {
    stop(
      sprintf(
        paste0(
          "Dataset %s: `omit_values` must be a single string or number, or a list of them, ",
          "on the `traits` entr%s for %s. ",
          "Quote values YAML would otherwise read as true, false or missing, such as `\"no\"`, `\"n\"` or `\".na\"`."
        ),
        dataset_id, ifelse(sum(invalid) > 1, "ies", "y"),
        paste0("`", var_in[invalid], "`", collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # `util_traits_to_df()` gives one row per entry, except that an entry with a
  # field holding several values spreads over that many rows, and one with an
  # empty field (`trait_name:` with nothing after it, as an unused entry in
  # `austraits.build` has) gives none. Repeat each entry's values over its own
  # rows, so that they line up with `traits_table`.
  n_rows <- vapply(
    metadata_traits, function(entry) NROW(util_traits_to_df(list(entry))), integer(1)
  )

  rep(omit_values, n_rows)
}


#' Replace values matching a whole word/phrase, one trait at a time
#'
#' Shared engine behind `process_replace_synonyms()` (database-wide `traits.yml`
#' synonyms) and `match: word` entries in a dataset's `metadata$substitutions`.
#' For each trait declaring rules, escapes and word-bounds every `find`, combines
#' them into one named replacement vector, and applies it with a single
#' `stringr::str_replace_all()` call. A value that holds several space-delimited
#' categorical values has each replaced independently, and a `find` occurring as
#' part of a longer word is left alone.
#'
#' `str_replace_all()`'s named-vector form applies its patterns *sequentially*,
#' each one re-scanning the previous pattern's output -- it is not a simultaneous
#' single pass. So if one rule's `replace` textually contains another rule's
#' `find` as a whole word, within the same `trait_name`, the two rules chain
#' unintentionally (e.g. `c(wing = "wings", wings = "winged_thing")` applied to
#' `"wing"` yields `"winged_thing"`, not `"wings"`). This function does not guard
#' against that -- callers validate it instead (see `dataset_test()`'s check on
#' `match: word` substitutions).
#'
#' @param data Tibble with `trait_name` and `value` columns
#' @param replace_table Tibble with `trait_name`, `find` and `replace` columns,
#'   already lower-cased
#'
#' @return `data`, with matching words/phrases in `value` replaced
#' @importFrom rlang .data
#' @noRd
process_word_replace <- function(data, replace_table) {

  if (nrow(replace_table) == 0 || !all(c("trait_name", "find", "replace") %in% names(replace_table))) {
    return(data)
  }

  # One named replacement vector per trait, since a trait value may declare
  # several rules and a trait several values. Patterns are escaped and word-bounded.
  replace_table <- replace_table %>%
    dplyr::filter(.data$find != "", .data$find != .data$replace) %>%
    dplyr::mutate(
      pattern = stringr::str_c("\\b", stringr::str_escape(.data$find), "\\b")
    ) %>%
    dplyr::group_by(.data$trait_name) %>%
    dplyr::summarise(
      replacements = list(purrr::set_names(.data$replace, .data$pattern)),
      .groups = "drop"
    )

  # Replace one trait at a time: the traits declaring rules are few, while `data`
  # can run to millions of rows, so this avoids touching rows that cannot match.
  for (i in seq_len(nrow(replace_table))) {
    j <- which(data[["trait_name"]] == replace_table[["trait_name"]][i])

    if (length(j) > 0) {
      data[["value"]][j] <-
        stringr::str_replace_all(
          data[["value"]][j],
          replace_table[["replacements"]][[i]]
        ) %>%
        # Two different raw words can map to the same preferred value (e.g. both
        # `white` and `cream` -> `white_cream`), which would otherwise leave a
        # duplicated token in a multi-value cell (`white_cream white_cream`).
        # Collapsing to unique tokens preserves first-occurrence order.
        purrr::map_chr(~ stringr::str_c(unique(stringr::str_split(.x, "\\s+")[[1]]), collapse = " "))
    }
  }

  data
}


#' Replace trait values with their preferred synonym
#'
#' Applies the database-wide trait value synonyms declared in `traits.yml`. A categorical
#' trait value may list synonyms in its description using the convention
#' `(Synonyms, first, second)`; every listed synonym found in the data is replaced by the
#' value that declares it.
#'
#' Matching is on whole words -- see `process_word_replace()`, the shared engine this
#' function builds its replacement table for. Values reaching this point are already
#' lower-cased, which is why the synonyms are lower-cased too.
#'
#' Called from `process_parse_data()` *after* dataset substitutions have been applied, so
#' that a curated, dataset-specific substitution takes precedence over the database-wide
#' synonym for the same value.
#'
#' @param data Tibble with `trait_name` and `value` columns
#' @param definitions Trait definitions for this dataset -- the `elements` of the
#'   `traits.yml` schema, keyed by `trait_name`
#'
#' @return `data`, with synonyms in `value` replaced by their preferred value
#' @importFrom rlang .data
#' @noRd
process_replace_synonyms <- function(data, definitions) {

  if (is.null(definitions) || length(definitions) == 0) {
    return(data)
  }

  # Collect the synonyms declared by each trait value's description
  synonym_table <-
    purrr::imap_dfr(definitions, function(trait_definition, trait_name) {
      if (is.null(trait_definition[["allowed_values_levels"]])) {
        return(NULL)
      }
      purrr::imap_dfr(
        trait_definition[["allowed_values_levels"]],
        function(trait_value_description, trait_value) {
          synonyms <- util_extract_synonyms(trait_value_description)
          if (length(synonyms) == 0) {
            return(NULL)
          }
          tibble::tibble(
            find = synonyms,
            replace = trait_value,
            trait_name = trait_name
          )
        }
      )
    })

  process_word_replace(data, synonym_table)
}


#' Format contributors from list into tibble
#'
#' Format contributors, read in from the `metadata.yml` file. Converts from list to tibble.
#'
#' @param my_list List of input information
#' @param dataset_id Identifier for a particular study in the AusTraits database
#' @param schema Schema for traits.build
#'
#' @return Tibble with details of contributors
#' @importFrom rlang .data
#'
#' @examples
#' \dontrun{
#' process_format_contributors(read_metadata("data/Falster_2003/metadata.yml")$contributors)
#' }
process_format_contributors <- function(my_list, dataset_id, schema) {

    if (length(unlist(my_list$data_collectors)) > 1) {
      contributors <-
        my_list$data_collectors %>%
        traits.use::convert_list_to_df2() %>%
        dplyr::mutate(dataset_id = dataset_id) %>%
        dplyr::filter(!is.na(.data$last_name))
    } else {
      contributors <- tibble::tibble(dataset_id = character())
    }

    contributors <-
      contributors %>%
      process_add_all_columns(
        names(schema[["database"]][["elements"]][["contributors"]][["elements"]]),
        add_error_column = FALSE)

  contributors
}

#' Format identifiers from list into tibble
#'
#' Format identifiers, read in from the `metadata.yml` file. Converts from list to tibble.
#'
#' @param my_list List of input information
#' @param dataset_id Identifier for a particular study in the AusTraits database
#' @param schema Schema for traits.build
#'
#' @return Tibble with details of identifiers
#' @importFrom rlang .data
#'
#' @examples
#' \dontrun{
#' process_format_identifiers(read_metadata("data/Falster_2003/metadata.yml")$identifiers)
#' }
process_format_identifiers <- function(my_list, dataset_id, schema) {

    # `my_list` is the identifiers list itself, as read from `metadata.yml`
    if (length(unlist(my_list)) > 0) {
      identifiers <-
        my_list %>%
        traits.use::convert_list_to_df2() %>%
        dplyr::mutate(dataset_id = dataset_id)
    } else {
      identifiers <- tibble::tibble(dataset_id = character())
    }

    identifiers <-
      identifiers %>%
      process_add_all_columns(
        names(schema[["database"]][["elements"]][["identifiers"]][["elements"]]),
        add_error_column = FALSE)

  identifiers
}

process_format_methods <- function(metadata, dataset_id, sources, contributors,
                                   additional_fields = character()) {

  # References are `dataset` (the dataset itself), `source` (for a compilation,
  # the studies observations were taken from) or `secondary` (later publications
  # re-using the same data). Only the dataset-level ones are written here: each
  # observation names its `source` in `traits$source_id`, which is looked up in
  # `sources` directly, so repeating them per method would only multiply rows
  sources_flat <- util_flatten_sources(metadata$source)

  dataset_key <- metadata$source$dataset$key
  secondary_keys <- sources_flat$key[sources_flat$type == "secondary"]

  # Combine collectors to add into the methods table
  collectors_tmp <-
    stringr::str_c(contributors$given_name, " ",
                   contributors$last_name,
                   ifelse(!is.na(contributors$additional_role),
                          paste0(" (", contributors$additional_role, ")"),
                          ""))  %>% paste(collapse = ", ")

  ## Create methods table, merging methods for dataset and trait
  methods <-
    dplyr::full_join(by = "dataset_id",
      # Methods used to collect each trait
      metadata[["traits"]] %>%
        process_generate_method_ids() %>%
        dplyr::mutate(dataset_id = dataset_id) %>%
        dplyr::select("dataset_id", everything())
      ,
      # Methods for entire study
      metadata$dataset %>%
        traits.use::convert_list_to_df1() %>%
        tidyr::spread(.data$key, .data$value) %>%
        dplyr::mutate(dataset_id = dataset_id) %>%
        dplyr::select(
          -dplyr::any_of(
            c("original_file", "notes", "data_is_long_format", "taxon_name", "trait_name",
              "population_id", "individual_id", "repeat_measurements_id", "value_type",
              "location_name", "source_id", "value", "entity_type", "collection_date",
              "collection_date_format", "collection_date_timezone",
              "custom_R_code", "replicates", "measurement_remarks", "basis_of_value",
              "basis_of_record", "life_stage", "unit_in",
              # The database's own traits table columns, set like `measurement_remarks`
              additional_fields)))
      ) %>%
      full_join(by = "dataset_id",
      # References
        tibble::tibble(
          dataset_id = dataset_id,
          dataset_id_type = metadata$source$dataset$bibtype,
          dataset_id_citation = bib_print(sources[[dataset_key]]),
          secondary_id = ifelse(
            length(secondary_keys) > 0,
            secondary_keys %>% paste(collapse = "; "),
            NA_character_
          ),
          secondary_citation = ifelse(
            length(secondary_keys) == 0, NA_character_,
            purrr::map_chr(secondary_keys, ~sources[[.x]] %>% bib_print) %>%
              paste(collapse = "; ") %>%
              stringr::str_replace_all("\\.;", ";")
          )
        )
      ) %>%
    dplyr::mutate(
      data_collectors = collectors_tmp,
      assistants = ifelse(is.null(metadata$contributors$assistants), NA_character_,
                                      metadata$contributors$assistants),
      dataset_curators = metadata$contributors$dataset_curators
      )

  methods
}

#' Standardise species names
#'
#' Enforces some standards on species names.
#'
#' @param x Vector, dataframe or list containing original species names
#'
#' @importFrom stringr str_squish
#' @return Vector with standardised species names
process_standardise_names <- function(x) {

  f <- function(x, find, replace) {
    gsub(find, replace, x, perl = TRUE)
  }

  x %>%
    ## Capitalise first letter, but not hybrid `x` at start
    f("^([a-z])", "\\U\\1") %>%
    f("^[Xx]\\s", "x ") %>%

    ## sp. not sp or spp
    f("\\ssp(\\s|$)", " sp.\\1") %>%
    f("\\sspp.(\\s|$)", " sp.\\1") %>%
    f("\\sspp(\\s|$)", " sp.\\1") %>%
    f("\\sspp(\\s|$)", " sp.\\1") %>%

    ## subsp. not ssp, ssp., subsp or sub sp.
    f("\\sssp(\\s|$)", " subsp.\\1") %>%
    f("\\sssp.(\\s|$)", " subsp.\\1") %>%
    f("\\ssubsp(\\s|$)", " subsp.\\1") %>%
    f("\\ssub sp.(\\s|$)", " subsp.\\1") %>%

    ## var. not var
    f("\\svar(\\s|$)", " var.\\1") %>%

    ## aff. not affin, aff, affn
    f("\\saffin(\\s|$)", " aff.\\1") %>%
    f("\\saff(\\s|$)", " aff.\\1") %>%
    f("\\saffn(\\s|$)", " aff.\\1") %>%

    ## f. not forma
    f("\\sforma(\\s|$)", " f.\\1") %>%

    ## Remove " ms" if present
    f("\\sms(\\s|$)", "\\1") %>%

    ## Remove " s.l" or " s.s." if present
    f("\\ssl(\\s|$)", "\\1") %>%
    f("\\ss\\.l\\.(\\s|$)", "\\1") %>%
    f("\\sss(\\s|$)", "") %>%
    f("\\ss\\.s\\.(\\s|$)", "\\1") %>%

    ## Clean white space
    #f("[\\s]+", " ") %>%
    stringr::str_squish()

}

#' Apply taxonomic updates
#'
#' Applies taxonomic updates to the study data from the `metadata.yml` file.
#'
#' @param data Tibble or dataframe containing the study data
#' @param metadata Yaml file with metadata
#'
#' @return Tibble with the taxonomic updates applied
process_taxonomic_updates <- function(data, metadata) {
  out <- data

  # Copy original species name to a new column
  out[["original_name"]] <- out[["taxon_name"]]
  # Create a column for `taxonomic_resolution`
  out[["taxonomic_resolution"]] <- NA_character_

  # Now make any replacements specified in metadata yaml
  ## Read metadata table, quit if empty
  substitutions_table <-  traits.use::convert_list_to_df2(metadata[["taxonomic_updates"]])

  if (any(is.na(substitutions_table[1])) || nrow(substitutions_table) == 0) {
    return(out)
  }

  # If the substitutions table exists, but there is no taxonomic resolution specified, create a column
  if (is.null(substitutions_table[["taxonomic_resolution"]])) {
    substitutions_table[["taxonomic_resolution"]] <- NA
  }

  to_update <- rep(TRUE, nrow(out))

  ## Makes replacements, row by row for both taxon_name and adds taxonomic_resolution for each name
  for (i in seq_len(nrow(substitutions_table))) {

    j <- which(out[["taxon_name"]] == substitutions_table[["find"]][i])
    if (length(j) > 0) {
      out[["taxon_name"]][j] <- substitutions_table[["replace"]][i]
      out[["taxonomic_resolution"]][j] <- substitutions_table[["taxonomic_resolution"]][i]
      to_update[j] <- FALSE
    }
  }

  # For any that haven't been updated, run script to standardize names
  out[["taxon_name"]][to_update] <- process_standardise_names(out[["taxon_name"]][to_update])

  ## Return updated table
  out

}

# Ranks at or below species, whose names are binomials or trinomials and so are
# matched against the taxon list in full. Names at any coarser rank are matched
# on their first word alone -- see `util_name_to_match_to()`.
#
# The list is botanical, which is a limitation rather than a decision. The
# invertebrate ranks used by `ausinvertraits.build` (subfamily, suborder,
# subgenus, superfamily, supertribe, tribe) are all coarser than species, so
# first-word matching is right for them -- but a rank *below* species that is
# missing here would be silently truncated to its genus. Moving this into the
# schema is tracked as part of #225; `test-taxonomic-resolution.R` pins the
# behaviour meanwhile.
ranks_at_or_below_species <-
  c("species", "subspecies", "series", "variety", "form")


#' Find the part of a taxon name that matches can be made against
#'
#' Names at or below species rank are matched in full; names at coarser ranks
#' (genus, family, order, and the invertebrate ranks) are matched on their
#' first word, since that is the only part naming the taxon. A bracketed
#' qualifier -- `Acacia sp. [Kimberley]` -- is dropped either way.
#'
#' @param taxon_name Character vector of taxon names
#' @param taxon_rank Character vector of ranks, the same length as `taxon_name`
#'
#' @return Character vector of names to match against the taxon list
#' @keywords internal
util_name_to_match_to <- function(taxon_name, taxon_rank) {
  ifelse(
    !taxon_rank %in% ranks_at_or_below_species,
    stringr::word(taxon_name, 1),
    stringr::str_replace(taxon_name, " \\[.+", "")
  )
}


#' Apply taxonomic updates to a processed dataset
#'
#' Applies the taxon list to a dataset processed by [dataset_process()].
#'
#' @param database_raw A dataset processed by [dataset_process()]: a list of tables without taxonomic updates applied
#' @param taxa Taxon list
#'
#' @return The same list of tables, with taxonomic updates applied
#' @importFrom dplyr contains
#' @importFrom rlang .data
#'
#' @export
dataset_update_taxonomy <- function(database_raw, taxa) {

  columns_in_taxon_list <- names(taxa)

  # Incoming table from `database_raw` is a list of all taxa for the study
  # `original_name` and `aligned_name` will be different if
  # there were taxonomic_updates specified in metadata file
  database_raw$taxonomic_updates <-
    database_raw$taxonomic_updates %>%
    dplyr::left_join(
      by = "aligned_name",
      taxa %>% dplyr::select(
        c(dplyr::all_of(c("taxon_name")), dplyr::any_of(dplyr::contains("align"))))
    ) %>%
    dplyr::distinct() %>%
    dplyr::arrange(.data$aligned_name)

  database_raw$traits <-
    database_raw$traits %>%
    dplyr::rename(dplyr::all_of(c("aligned_name" = "taxon_name"))) %>%
    dplyr::left_join(by = "aligned_name",
              taxa %>% dplyr::select(dplyr::all_of(c("aligned_name", "taxon_name")))
              ) %>%
    dplyr::select(dplyr::all_of(c("dataset_id", "source_id", "taxon_name")), dplyr::everything()) %>%
    # For taxa where there is no `taxon_name` to matched to a `aligned_name`,
    # maintain the `aligned_name` as the `taxon_name`
    dplyr::mutate(
      taxon_name = ifelse(is.na(.data$taxon_name), .data$aligned_name, .data$taxon_name),
    ) %>%
    dplyr::select(-dplyr::all_of(c("aligned_name")))

  # in the chunk above, if the traits table is empty (i.e. all values in excluded data)
  # the column `taxon_name` becomes logical and then datasets can't bind
  if (nrow(database_raw$traits) == 0) {
    database_raw$traits <- database_raw$traits %>%
      dplyr::mutate(taxon_name = as.character(.data$taxon_name))
  }

  species_tmp <-
    database_raw$traits %>%
    dplyr::select(dplyr::all_of(c("taxon_name", "taxonomic_resolution"))) %>%
    dplyr::distinct() %>%
    util_df_convert_character() %>%
    dplyr::mutate(
      # If no taxonomic resolution is specified from taxonomic_updates,
      # then the name's taxonomic resolution is the taxon_rank for the taxon name
      taxonomic_resolution = ifelse(
        .data$taxon_name %in% taxa$aligned_name,
        taxa$taxon_rank[match(.data$taxon_name, taxa$aligned_name)],
        .data$taxonomic_resolution),
      taxon_rank = .data$taxonomic_resolution,
      # Create variable `name_to_match_to` which specifies the part of the taxon name to which matches can be made
      # This step requires `taxon_rank`
      name_to_match_to =
        util_name_to_match_to(.data$taxon_name, .data$taxon_rank)
    ) %>%
    # Remove `taxon_rank`, as it is about to be merged back in, but matches will now be possible to more rows
    dplyr::select(-dplyr::any_of(c("taxon_rank", "taxonomic_resolution"))) %>%
    util_df_convert_character() %>%
    # Merge in all data from taxa
    dplyr::left_join(by = c("taxon_name"),
      taxa %>% dplyr::select(-dplyr::any_of(dplyr::contains("align"))) %>%
              dplyr::distinct(.data$taxon_name, .keep_all = TRUE) %>%
              util_df_convert_character()
    ) %>%
    dplyr::arrange(.data$taxon_name) %>%
    dplyr::select(-dplyr::any_of(c("name_to_match_to", "aligned_name")))

  database_raw$taxa <-
    species_tmp %>%
    dplyr::bind_rows() %>%
    dplyr::arrange(.data$taxon_name) %>%
    dplyr::distinct(.data$taxon_name, .keep_all = TRUE) %>%
    dplyr::select(dplyr::any_of(columns_in_taxon_list))

  # Now `taxonomic_resolution` be removed from the traits table
  database_raw$traits <-
    database_raw$traits %>%
      dplyr::select(-dplyr::all_of(c("taxonomic_resolution")))

  database_raw$excluded_data <-
    database_raw$excluded_data %>%
      dplyr::select(-dplyr::all_of(c("taxonomic_resolution")))

  database_raw
}


#' Apply taxonomic updates to a processed dataset
#'
#' Alias for [dataset_update_taxonomy()].
#'
#' Wenk et al. 2024 (*Ecological Informatics* 83:102773) names this step
#' `data_update_taxonomy` in the Fig. 1 pipeline diagram, but no such function
#' has ever existed, so the published workflow could not be run as written.
#' The paper is the public specification of this workflow, so the name it
#' documents resolves here rather than being treated as an erratum.
#'
#' @inheritParams dataset_update_taxonomy
#'
#' @return The same list of tables, with taxonomic updates applied
#' @export
data_update_taxonomy <- function(database_raw, taxa) {
  dataset_update_taxonomy(database_raw, taxa)
}


#' Add version information to a database
#'
#' @param database A compiled database
#' @param version Version number
#' @param git_sha Git SHA
#'
#' @return The database, with version information added
#' @export
build_add_version <- function(database, version, git_sha) {

  database$build_info <- list(
    version = version,
    git_SHA = git_sha,
    session_info = database$build_info$session_info
  )

  database
}

#' Run a database repository's post-build step
#'
#' A database repository may define `post_build <- function(database) { ...;
#' database }` in `R/post_build.R`, for processing applied to the whole
#' database once its datasets are combined, such as adding a column or moving
#' a context into the traits table. Every pipeline [build_setup_pipeline()]
#' writes calls this after [build_add_version()] and before the database is
#' saved.
#'
#' `post_build()` runs on every rebuild of the combined database, including a
#' `targets` or `remake` rebuild after one dataset changes, so it should be
#' quick. Outputs derived from the finished database that are wanted only when
#' publishing it, such as a flattened copy or parquet files, belong in
#' `post_export()` in `R/post_export.R` instead, which [build_post_export()]
#' runs when asked and no build runs.
#'
#' What `post_build()` returns replaces the database; there is no second,
#' "processed" copy. It must therefore return the database, with every
#' component it was given, and anything else is an error. Side effects, such as
#' writing files, are allowed.
#'
#' The file is sourced into a fresh environment whose parent is the search path
#' rather than the global environment. `post_build()` sees attached packages
#' (`library(traits.build)` attaches traits.build and its `Depends`), including
#' any the file attaches with `library()` outside `post_build()`, and whatever
#' the file itself defines, but not objects a pipeline happens to leave in the
#' global environment, which differ between `build.R` and a `targets` worker.
#' A package attached inside `post_build()` is not seen in a fresh session such
#' as a `targets` worker: attach it at the top of the file, or call it as
#' `pkg::fun()`. Other files in `R/` are not sourced; source one from
#' `R/post_build.R` if `post_build()` needs it. Only `R/post_build.R` itself is
#' tracked, though: the `targets` and `remake` pipelines do not rebuild the
#' database when a file it sources changes, and the md5 recorded below does not
#' cover that file. Code that should trigger a rebuild belongs in
#' `R/post_build.R`.
#'
#' When the step runs, `database$build_info$post_build` records the file and
#' the md5 checksum of its contents, so the code that last changed the database
#' can be identified even when it was not committed. Line endings are
#' normalised to `\n` before the checksum is taken, so a checkout with Windows
#' line endings records the same checksum as one on macOS or Linux; for a file
#' with `\n` endings it is the checksum `tools::md5sum()` gives the file.
#'
#' @param database Database object, as returned by [build_add_version()]
#' @param file Path to the file defining `post_build()`. If the file does not
#'  exist, or `file` is `character(0)` (as the `targets` pipeline passes when
#'  there is no file), the database is returned unchanged and nothing is
#'  recorded.
#'
#' @return The database `post_build()` returned, with
#'  `build_info$post_build` added; or `database` unchanged if there is no file
#' @seealso [build_setup_pipeline()], [build_add_version()], [build_post_export()]
#' @export
#' @examples
#' \dontrun{
#' # In R/post_build.R
#' post_build <- function(database) {
#'   database$traits <- dplyr::mutate(database$traits, curve_id = NA_character_)
#'   database
#' }
#'
#' # In the pipeline, after `build_add_version()`
#' database <- build_post_process(database)
#' database$build_info$post_build
#' }
build_post_process <- function(database, file = "R/post_build.R") {

  if (!is.character(file) || length(file) > 1) {
    stop("`file` must be a single path, or `character(0)` for no post-build step", call. = FALSE)
  }

  if (length(file) == 0 || !file.exists(file)) {
    return(database)
  }

  md5 <- util_md5_text_file(file)

  post_build <- util_source_hook(file, "post_build", "post_build(database)")

  message(green(sprintf("Running `post_build()` from `%s`", file)))
  processed <- post_build(database)

  # The usual mistake is ending the function on something other than the
  # database -- an assignment such as `database$traits <- ...`, or a call that
  # writes a file -- whose value is then returned in its place
  fail <- function(problem) {
    stop(sprintf(
      paste0(
        "`post_build()` in `%s` %s.\n",
        "  It must return the database it was given, e.g. end the function with `database`."
      ),
      file, problem
    ), call. = FALSE)
  }

  if (!is.list(processed) || is.data.frame(processed)) {
    fail(sprintf("returned an object of class `%s`, not the database", paste(class(processed), collapse = "/")))
  }

  missing <- setdiff(names(database), names(processed))
  if (length(missing) > 0) {
    fail(sprintf("returned a database without %s", paste0("`", missing, "`", collapse = ", ")))
  }

  tables <- names(database)[vapply(database, is.data.frame, logical(1))]
  not_tables <- tables[!vapply(processed[tables], is.data.frame, logical(1))]
  if (length(not_tables) > 0) {
    fail(sprintf("returned a database in which %s %s no longer a table",
                 paste0("`", not_tables, "`", collapse = ", "), if (length(not_tables) > 1) "are" else "is"))
  }

  # Rebuilding the database with `lapply()`, or subsetting it with `[`, drops
  # its class, which `austraits`' print method dispatches on
  if (!inherits(processed, "traits.build")) {
    class(processed) <- class(database)
  }

  processed$build_info$post_build <- list(file = file, md5 = md5)

  processed
}

#' Run a database repository's export step
#'
#' A database repository may define `post_export <- function(database, path)`
#' in `R/post_export.R`, for outputs derived from the finished database that are
#' wanted only when it is published: a flattened copy, parquet files, other
#' formats. No build runs it, so it adds nothing to a rebuild; it runs when this
#' is called, from a repository's release script, or by [build_export()] after
#' a `targets` build.
#'
#' Processing that belongs in the database itself, applied on every build,
#' goes in `post_build()` in `R/post_build.R` instead; see
#' [build_post_process()]. `post_export()` cannot change the database: its
#' return value is ignored, and what it writes is derived from the database as
#' built.
#'
#' The file is sourced as for [build_post_process()], into a fresh environment
#' whose parent is the search path. The file is separate from `R/post_build.R`
#' because `targets` rebuilds the database whenever `R/post_build.R` changes,
#' and an edit to export code should not.
#'
#' @param database Database object, as built by the pipeline
#' @param path Directory `post_export()` should write into; created if missing
#' @param file Path to the file defining `post_export()`. If the file does not
#'  exist, nothing is run.
#'
#' @return `path`, invisibly
#' @seealso [build_post_process()], [build_export()]
#' @export
#' @examples
#' \dontrun{
#' # In R/post_export.R
#' post_export <- function(database, path) {
#'   flattened <- traits.use::flatten_database(database)
#'   saveRDS(flattened, file.path(path, "database-flattened.rds"))
#' }
#'
#' # In a release script
#' database <- readRDS("export/data/curr/database.rds")
#' build_post_export(database, "export/data/release")
#' }
build_post_export <- function(database,
                              path = file.path("export", "data", "curr"),
                              file = "R/post_export.R") {

  if (!is.character(file) || length(file) != 1) {
    stop("`file` must be a single path", call. = FALSE)
  }

  if (!file.exists(file)) {
    return(invisible(path))
  }

  post_export <- util_source_hook(file, "post_export", "post_export(database, path)")

  dir.create(path, showWarnings = FALSE, recursive = TRUE)
  message(green(sprintf("Running `post_export()` from `%s` into `%s`", file, path)))
  post_export(database, path)

  invisible(path)
}

#' Source a repository's hook file and return the function it defines
#'
#' @param file Path to the file
#' @param name Name of the function the file must define
#' @param usage How the function is called, for the error if it is missing
#'
#' @return The function
#' @noRd
util_source_hook <- function(file, name, usage) {

  # The parent is the search path, not the global environment: `build.R` leaves
  # every dataset and config object there and a `targets` worker leaves none, so
  # code leaning on them would work under one pipeline and fail under another.
  # Nor is it this package's namespace, which would expose internal functions.
  envir <- new.env(parent = parent.env(globalenv()))
  # `keep.source = TRUE` so a syntax error names the file, and a traceback from
  # the hook gives its line numbers
  sys.source(file, envir = envir, keep.source = TRUE)
  # `library()` attaches a package next to the global environment, above the
  # parent taken before the file ran, so a package the file attaches would be
  # out of sight in a fresh session and in sight on a re-run. Re-take the parent
  # now that the file has run.
  parent.env(envir) <- parent.env(globalenv())

  hook <- get0(name, envir = envir, inherits = FALSE)
  if (!is.function(hook)) {
    stop(sprintf("`%s` must define a function `%s`", file, usage), call. = FALSE)
  }

  hook
}

#' md5 checksum of a text file, whatever its line endings
#'
#' `readLines()` accepts `\n`, `\r\n` and `\r` line endings, so the lines are
#' rejoined with `\n` (and a final `\n`) and the checksum taken of those bytes.
#' A file checked out with Windows line endings then gives the same checksum as
#' on macOS or Linux, and a file with `\n` endings gives its own md5.
#'
#' @param file Path to a text file
#'
#' @return The md5 checksum, as a string
#' @noRd
util_md5_text_file <- function(file) {
  normalised <- tempfile()
  on.exit(unlink(normalised), add = TRUE)
  # Binary, so that Windows does not write `\n` back out as `\r\n`
  lines <- readLines(file, warn = FALSE)
  writeBin(charToRaw(paste0(paste(lines, collapse = "\n"), "\n")), normalised)
  unname(tools::md5sum(normalised))
}

#' Export a database as plain text
#'
#' @param database A compiled database
#' @param path Pathway to save file
#'
#' @return csv files of tibbles containing traits, locations, contexts, methods, excluded_data,
#' taxonomic updates, taxa, contributors
#' @export
write_plaintext <- function(database, path) {

  unlink(path, TRUE)
  dir.create(path, FALSE, TRUE)

  # Capture information on build into text
  build_info <- utils::capture.output(print(database$build_info))
  writeLines(build_info, sprintf("%s/build_info.md", path))

  # Save definitions
  for (v in c("definitions", "schema", "metadata")) {
    yaml::write_yaml(database[[v]], sprintf("%s/%s.yml", path, v))
  }
  # Save references
  RefManageR::WriteBib(database$sources, sprintf("%s/sources", path))

  # Save tables. Which tables exist is taken from the database itself rather
  # than hardcoded, so a table added to the structure is exported without
  # needing an edit here -- `identifiers` was missing from this list for the
  # whole of 2.1.0, so exports silently dropped it.
  for (v in names(database)) {
    if (is.data.frame(database[[v]])) {
      readr::write_csv(database[[v]], sprintf("%s/%s.csv", path, v), na = "")
    }
  }
}

#' Identify duplicates preventing pivoting wider
#'
#' Run on a compiled database, this cannot see rows that are identical in every
#' column, because [traits.use::bind_databases()] drops them (with a warning
#' naming the dataset, from traits.use 0.1.1). To find the rows
#' behind a [dataset_test()] pivot failure, use [dataset_find_pivot_duplicates()].
#'
#' @param database_object Database object
#' @param dataset_ids `dataset_id`'s to check for duplicates; default is all of them
#'
#' @return Tibble with duplicates and pivot columns
#' @export
check_pivot_duplicates <- function(
  database_object,
  dataset_ids = unique(database_object$traits$dataset_id)
) {

  # Check for duplicates, as `check_pivot_wider()` does. `taxon_name` and
  # `original_name` are not needed for pivoting but are included for
  # informative purposes
  database_object$traits %>%
    dplyr::filter(.data$dataset_id %in% dataset_ids) %>%
    util_pivot_duplicates(extra_cols = c("taxon_name", "original_name")) %>%
    dplyr::select(
      dplyr::all_of(c("dataset_id", "trait_name", "number_of_duplicates",
      "taxon_name", "original_name", "observation_id", "value_type")), dplyr::everything()
    )

}
