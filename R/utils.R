#' Pipe operator
#'
#' See `magrittr::[\%>\%][magrittr::pipe]` for details.
#'
#' @name %>%
#' @rdname pipe
#' @keywords internal
#' @importFrom magrittr %>%
#' @export
#' @usage lhs \%>\% rhs
NULL

#' Read yaml (from package yaml)
#' @importFrom yaml read_yaml
#' @name read_yaml
#' @rdname read_yaml
NULL

#' write yaml (from package yaml)
#' @importFrom yaml write_yaml
#' @name write_yaml
#' @rdname write_yaml
NULL


#' Require an optional package
#'
#' Checks that a package listed under `Suggests` is available before it is used,
#' reporting the package name and why it is needed. In an interactive session
#' the user is offered the chance to install it.
#'
#' A thin wrapper around [rlang::check_installed()], kept as its own function so
#' that the missing-package branch can be exercised in tests without having to
#' uninstall the package.
#'
#' @param pkg Name of the required package
#' @param reason Sentence completing "The package is required ..." explaining
#'   what the package is needed for
#'
#' @return Called for its side effect. Returns `NULL` invisibly if `pkg` is
#'   available, otherwise throws an error.
#' @keywords internal
util_require_package <- function(pkg, reason) {
  rlang::check_installed(pkg, reason = reason)
}

#' Read in a csv as a tibble with column types as characters
#'
#' Reads in a csv file using the `read_csv` function from readr
#' with columns as characters.
#'
#' @param ... Arguments passed to the `read_csv()`
#'
#' @return A tibble
#' @export
read_csv_char <- function(...) {
  readr::read_csv(..., col_types = cols(.default = "c"), progress = FALSE)
}

#' Convert NULL values to a different value
#'
#' `util_replace_null` converts NULL values a different value. Default is
#' converting NULL to NA.
#'
#' @param x A NULL value or a non-NULL object
#' @param val Specify what the null value should be returned as, default is NA
#'
#' @return NA or a non-NULL object
#' @examples \dontrun{
#' util_replace_null(NULL)
#' }
util_replace_null <- function(x, val = NA) {
  if (is.null(x)) return(val)
    x
}


#' Convert all columns in data frame to character

#' @param df A dataframe
#'
#' @return A dataframe
#'
#' @examples lapply(traits.build:::util_df_convert_character(dplyr::starwars), class)
util_df_convert_character <- function(df) {
  dplyr::mutate(df, dplyr::across(dplyr::everything(), as.character))
}

#' Extract a trait element from the definitions$traits$elements
#'
#' @param i A value within the definitions$traits$elements list which refers to types of traits
#' @param my_list The list that contains the element we're interested in (i.e. definitions$traits$elements)
#' @param var The type of variable of a trait
#'
#' @return The element/properties of a trait
#'
#' @export
#' @examples
#' \dontrun{
#' util_extract_list_element(1, definitions$traits$elements, "units")
#' }
util_extract_list_element <- function(i, my_list, var) {
  extract <- function(i) i %>% lapply(function(x) my_list[[x]][[var]]) %>% lapply(util_replace_null)

  # Looked up once per distinct element: a traits table has millions of rows
  # but only a few traits. Where an element is not a single plain value,
  # `unlist()` would not give one value per element, so every row is looked up
  distinct <- unique(i)
  values <- extract(distinct)
  single <- vapply(values, function(v) is.atomic(v) && !is.factor(v) && length(v) == 1, logical(1))
  if (!all(single)) {
    return(extract(i) %>% unlist())
  }

  unlist(values)[match(i, distinct)]
}



#' Sort a vector independently of the session's locale
#'
#' `sort()`, `order()` and `as.factor()` all collate character vectors
#' according to `LC_COLLATE`, so the same input is ordered differently
#' depending on the machine. Anything derived from that order (notably the
#' ids generated during a build) then differs between machines too. Sorting
#' with `method = "radix"` always collates in the C locale, which is the order
#' the database has always been built in on CI, and gives a reproducible result.
#'
#' `NA` values are dropped.
#'
#' @param x A vector
#'
#' @return `x`, sorted, with any `NA` removed
#' @keywords internal
util_sort_locale_independent <- function(x) {
  x[order(x, method = "radix", na.last = NA)]
}

#' Number a vector's unique values independently of the session's locale
#'
#' Replacement for `as.integer(as.factor(x))`, which numbers values by their
#' locale-collated order. `NA` is returned for `NA`, matching the behaviour of
#' `as.factor()`.
#'
#' @param x A vector
#'
#' @return Integer vector giving the position of each element of `x` among its
#'   sorted unique values
#' @keywords internal
util_index_locale_independent <- function(x) {
  match(x, util_sort_locale_independent(unique(x)))
}


#' Build the error message for a context `var_in` that names no column
#'
#' Reports the dataset, each affected `context_property`, and the column name
#' that is missing -- the three things the raw tidyselect failure did not name
#' (#247). Where a close match exists among the available columns it is
#' suggested, since the usual cause is a typo.
#'
#' @param contexts Contexts tibble, as returned by `process_format_contexts()`
#' @param missing_var_in Character vector of `var_in` values not found
#' @param data_columns Character vector of columns in the data, after
#'   `custom_R_code` has run
#' @param traits_fields Character vector of fields declared on the `traits`
#'   entries of `metadata.yml`, the other place a `var_in` may be satisfied
#'
#' @return A length-1 character string
#' @keywords internal
util_context_var_in_message <- function(contexts, missing_var_in,
                                        data_columns, traits_fields = character()) {

  dataset_id <- unique(contexts[["dataset_id"]])
  if (length(dataset_id) != 1 || is.na(dataset_id)) dataset_id <- "(unknown)"

  # `var_in` -> the context properties it was declared for
  properties <- function(v) {
    p <- unique(contexts[["context_property"]][contexts[["var_in"]] %in% v])
    paste(sprintf("'%s'", p), collapse = ", ")
  }

  # The usual cause is a typo, so point at the nearest available name. Edit
  # distance rather than `agrep()`, which matches on substrings and so offers
  # wild suggestions for short names.
  candidates <- unique(c(data_columns, traits_fields))
  suggestion <- function(v) {
    if (length(candidates) == 0) return("")
    d <- utils::adist(v, candidates, ignore.case = TRUE)[1, ]
    near <- candidates[d == min(d) & d <= max(1, floor(nchar(v) / 3))]
    if (length(near) == 0) return("")
    sprintf(" (did you mean %s?)", paste(sprintf("`%s`", near), collapse = " or "))
  }

  lines <- purrr::map_chr(
    missing_var_in,
    ~sprintf("  - context_property %s declares `var_in: %s`%s",
             properties(.x), .x, suggestion(.x))
  )

  paste0(
    sprintf("Dataset %s declares contexts with `var_in` naming %s not present in the data:\n",
            dataset_id,
            ifelse(length(missing_var_in) > 1, "columns", "a column")),
    paste(lines, collapse = "\n"), "\n",
    "  A context `var_in` must name either a column of `data.csv` (after `custom_R_code` has run)\n",
    "  or a field declared on the `traits` entries of `metadata.yml` (e.g. `method_context`).\n",
    sprintf("  Columns in the data: %s\n", paste(data_columns, collapse = ", ")),
    sprintf("  Fields on the `traits` entries: %s", paste(traits_fields, collapse = ", "))
  )
}


#' Resolve declared `traits`-entry field values against the data
#'
#' A field set on the `traits` entries of `metadata.yml` for a context's
#' `var_in` (e.g. `leaf_temp: LfT_Rdark`, scoping that context to just the
#' traits declaring it) is read the way `process_parse_data()` reads every such
#' field: a declared value naming a column of `data.csv` (after `custom_R_code`
#' has run) stands for that column's contents, read per record, and anything
#' else is the literal value itself (e.g. `method_context: 250 mm branch`).
#' `process_format_contexts()` and `dataset_test()`'s context-consistency check
#' both need this same resolution, so it lives here rather than being
#' duplicated and drifting between the two (#276).
#'
#' A blank cell in such a column is a record with no value for the context,
#' not a context value, so `NA` is dropped -- as it is for a `var_in` naming a
#' column directly. Otherwise `dataset_test()` reported `NA` as a context value
#' missing from the metadata whenever the column had a gap.
#'
#' @param declared Character vector of values declared on the `traits` entries
#'   for one field (already unique and stripped of `NA`)
#' @param data Data frame to check declared values against -- `data.csv` with
#'   `custom_R_code` applied
#'
#' @return Character vector of resolved values, without `NA`
#' @keywords internal
util_resolve_trait_field_values <- function(declared, data) {
  declared %>%
    purrr::map(~if (is.null(data[[.x]])) .x else unique(stats::na.omit(data[[.x]]))) %>%
    unlist(use.names = FALSE) %>%
    as.character() %>%
    unique()
}


#' Convert the `traits` entries of `metadata.yml` to a table
#'
#' `traits.use::convert_list_to_df2()`, one row per trait entry, without the
#' optional `omit_values` field. That field may hold several values, and
#' `convert_list_to_df2()` spreads an entry holding several over that many
#' rows, which would duplicate the trait wherever the table is used. Read it
#' from the entries themselves, as `process_parse_data()` does.
#'
#' @param metadata_traits The `traits` section of `metadata.yml`, as a list
#'
#' @return A tibble with one row per trait entry, or `NA` if there are none
#' @noRd
util_traits_to_df <- function(metadata_traits) {
  if (is.list(metadata_traits)) {
    metadata_traits <- lapply(metadata_traits, function(entry) {
      if (is.list(entry)) entry[["omit_values"]] <- NULL
      entry
    })
  }
  traits.use::convert_list_to_df2(metadata_traits)
}


#' Check the shape of a `traits` entry's `omit_values`
#'
#' Valid is a single string or number, or a list of them. Anything else is
#' invalid: a mapping, a nested list, an empty list, `.na`, and the YAML 1.1
#' booleans `yes`, `no`, `true`, `false`, `on`, `off`, `y` and `n`, which
#' `yaml::read_yaml()` reads as `TRUE` or `FALSE` unless they are quoted.
#'
#' @param x The value of `omit_values`, as read from `metadata.yml`
#'
#' @return `TRUE` or `FALSE`
#' @noRd
util_omit_values_valid <- function(x) {
  is_scalar <- function(v) {
    (is.character(v) || is.numeric(v)) && length(v) == 1 && !(is.na(v) && !is.nan(v))
  }
  if (length(x) == 0 || !is.null(names(x))) {
    return(FALSE)
  }
  if (is.list(x)) {
    return(all(vapply(x, is_scalar, logical(1))))
  }
  all(vapply(as.list(x), is_scalar, logical(1)))
}

#' Trait types a database may declare
#'
#' The values `type` may take in a trait's definition in `config/traits.yml`:
#' `numeric`, `categorical`, `monthly_presence` and `text`, as listed under
#' `trait_type` in the traits.build schema, which describes each. The type
#' decides which checks the build applies to the trait's values, so a trait
#' whose type is none of these would have its values pass through unchecked.
#'
#' @param schema The traits.build schema, as returned by [get_schema()]
#'
#' @return Character vector of trait types
#' @keywords internal
util_trait_types <- function(schema = get_schema()) {
  names(schema[["trait_type"]][["values"]])
}

#' Names of the traits of a given type
#'
#' @param definitions Trait definitions keyed by `trait_name` -- the `elements`
#'   of `traits.yml`, or the subset of them returned by [dataset_configure()]
#' @param types Character vector of trait types
#'
#' @return Character vector of the names of traits whose `type` is in `types`
#' @keywords internal
util_traits_of_type <- function(definitions, types) {
  if (length(definitions) == 0) return(character(0))
  is_type <- purrr::map_lgl(definitions, ~ length(.x[["type"]]) == 1 && .x[["type"]] %in% types)
  names(definitions)[is_type]
}

#' Find trait definitions whose `type` is missing or not supported
#'
#' @inheritParams util_traits_of_type
#' @inheritParams util_trait_types
#'
#' @return Character vector with one entry per offending trait, naming it and
#'   its type (e.g. "flowering_time (`categorial`)"); empty if every trait
#'   declares a supported type
#' @keywords internal
util_unsupported_trait_types <- function(definitions, schema = get_schema()) {
  if (length(definitions) == 0) return(character(0))
  types <- purrr::map_chr(
    definitions,
    ~ if (length(.x[["type"]]) == 1) as.character(.x[["type"]]) else NA_character_
  )
  bad <- is.na(types) | !types %in% util_trait_types(schema)
  sprintf(
    "%s (%s)",
    names(types)[bad],
    ifelse(is.na(types[bad]), "no `type`", sprintf("`%s`", types[bad]))
  )
}

#' Check values have the `monthly_presence` format
#'
#' A `monthly_presence` value is twelve characters, one per month starting with
#' January, each `y` or `n` (either case).
#'
#' @param x Character vector
#'
#' @return Logical vector, `TRUE` where `x` has the format
#' @keywords internal
util_is_monthly_presence <- function(x) {
  grepl("^[YyNn]{12}$", x)
}


#'  Split and order cells with multiple values
#'
#'  `util_separate_and_sort`: For a vector x in which individual cell may have
#'  multiple values (separated by 'sep'), put the values within each cell in
#'  order and drop any value repeated within a cell.
#'
#'  With `order = "alphabetical"` the values are sorted, so `tree shrub` and
#'  `shrub tree` both become `shrub tree`. With `order = "input_order"` they keep
#'  the order they were given in, so the first value can carry meaning, and only
#'  the repeats are dropped (`tree shrub tree` becomes `tree shrub`). Which one a
#'  build uses is set by `trait_value_term_order` in the database's
#'  `config/metadata.yml`; see [util_trait_value_term_order()].
#'
#' @param x An individual cell with multiple values
#' @param sep A separator, a whitespace is the default
#' @param order `"alphabetical"` (the default) or `"input_order"`
#'
#' @return A vector of records, each with its values in the requested order and
#'   without repeats
#'
#' @examples \dontrun{
#' util_separate_and_sort("z y x")
#' util_separate_and_sort("z y x y", order = "input_order")
#' }
util_separate_and_sort <- function(x, sep = " ", order = "alphabetical") {

  order <- match.arg(order, util_trait_value_term_orders())

  # Find cells with multiple values, indicated by presence of sep
  i <- grep(sep, x)

  arrange_terms <-
    if (order == "alphabetical") {
      function(xi) xi %>% util_sort_locale_independent() %>% unique()
    } else {
      # `unique()` keeps the first occurrence of each value, in place
      unique
    }

  # For those cells, split, order, drop repeats, then combine
  x[i] <- x[i] %>%
      stringr::str_split(" ") %>%
      lapply(function(xi) xi %>% arrange_terms() %>% paste(collapse = " ")) %>%
      unlist()
  x

}

# The settings `trait_value_term_order` accepts, the first being the default.
# `inst/support/traits.build_schema.yml` documents the same values, and a test
# keeps the two in step.
util_trait_value_term_orders <- function() {
  c("alphabetical", "input_order")
}

#' Order in which a database writes the terms of a multi-term trait value
#'
#' A categorical trait value can hold several space-separated terms, such as
#' `shrub tree`. `trait_value_term_order`, in the `metadata` block of the
#' database's `config/metadata.yml`, says how they are written: `alphabetical`
#' sorts them, so the order carries no meaning, and `input_order` keeps the order
#' given by the source, so the first term may be the one it considered most
#' likely. Either way a repeated term is dropped. When the setting is absent the
#' order is `alphabetical`, which is how every database was built before the
#' setting existed. The setting is copied into the built database's `metadata`
#' with the rest of that block, which is how a user of the database can tell
#' whether term order carries meaning.
#'
#' @param resource_metadata The `metadata` block of the database's
#'   `config/metadata.yml`, as passed to [dataset_process()]
#'
#' @return `"alphabetical"` or `"input_order"`
#' @keywords internal
util_trait_value_term_order <- function(resource_metadata) {

  allowed <- util_trait_value_term_orders()
  order <- resource_metadata[["trait_value_term_order"]]

  if (is.null(order) || (length(order) == 1 && is.na(order))) {
    return(allowed[1])
  }

  if (!(is.character(order) && length(order) == 1 && order %in% allowed)) {
    stop(
      sprintf(
        "`trait_value_term_order` in the `metadata` block of `config/metadata.yml` must be one of %s, not %s.",
        paste(sprintf("`%s`", allowed), collapse = " or "),
        paste(sprintf("`%s`", format(order)), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  order
}

#' Taxonomic ranks counted as a species or a taxon within a species
#'
#' [dataset_new_taxa_trait_combinations()], and so the dataset report, counts
#' the taxon by trait combinations a dataset adds only for accepted taxa at one
#' of these ranks. The default is held in the schema, as the `default` of
#' `species_or_below_ranks` among the database's metadata: species, subspecies,
#' variety and form. A database whose taxon list writes its ranks differently
#' sets its own list as `species_or_below_ranks` in the `metadata` block of its
#' `config/metadata.yml`:
#'
#' ```
#' metadata:
#'   species_or_below_ranks: [species, subspecies]
#' ```
#'
#' The list replaces the default rather than adding to it. The setting is copied
#' into the built database's `metadata` with the rest of that block, which is
#' where this function reads it from.
#'
#' @param resource_metadata The `metadata` of a built database, or the
#'   `metadata` block of the database's `config/metadata.yml`. `NULL` (the
#'   default) gives the schema's default.
#'
#' @return A character vector of ranks
#' @keywords internal
util_species_or_below_ranks <- function(resource_metadata = NULL) {

  ranks <- resource_metadata[["species_or_below_ranks"]]

  if (is.null(ranks) || (is.atomic(ranks) && length(ranks) == 1 && is.na(ranks))) {
    documented <- get_schema(subsection = "database")[["elements"]][["metadata"]][["elements"]]
    return(as.character(unlist(documented[["species_or_below_ranks"]][["default"]])))
  }

  # A list of ranks read from YAML is a character vector, or a list of strings
  # where the metadata was not simplified on reading
  is_strings <-
    length(ranks) > 0 && is.null(names(ranks)) &&
    all(vapply(ranks, function(x) is.character(x) && length(x) == 1 && !is.na(x), logical(1)))
  ranks <- if (is_strings) trimws(unlist(ranks)) else character()

  if (length(ranks) == 0 || any(!nzchar(ranks))) {
    stop(
      "`species_or_below_ranks` in the `metadata` block of `config/metadata.yml` must be ",
      "a list of one or more ranks, such as `[species, subspecies]`.",
      call. = FALSE
    )
  }

  unique(ranks)
}

#' Working columns of the traits table
#'
#' Columns the build adds to the traits table while processing it, and later
#' overwrites or drops: in [process_parse_data()], `process_add_location_metadata()`,
#' [process_convert_units()], [process_create_observation_id()] and
#' [dataset_update_taxonomy()]. A database's own column of the same name would
#' be lost, so [util_additional_traits_table_fields()] does not allow these
#' names. A new working column belongs here too.
#'
#' @keywords internal
traits_working_columns <- c(
  "parsing_id", "parsing_id_tmp", "row_numbers", "taxonomic_resolution",
  "col_tmp",
  "i", "to", "ucn", "type", "to_convert",
  "pop_id_segment", "ind_id_segment", "check_for_ind",
  "aligned_name"
)

#' Columns a database adds to its traits table
#'
#' A database can add columns of its own to the `traits` table, for fields
#' recorded for all or most of its records, such as the kind of specimen
#' measured. `additional_traits_table_fields`, in the `metadata` block of the
#' database's `config/metadata.yml`, names each column and describes it:
#'
#' ```
#' additional_traits_table_fields:
#'   specimen_type: The kind of specimen the value was measured on.
#' ```
#'
#' A dataset sets each column the way it sets `measurement_remarks`: in the
#' `dataset` block of its `metadata.yml`, or on a trait's entry in `traits`,
#' as either a fixed value or the name of a column of `data.csv`. A dataset
#' that sets neither leaves the column empty. The columns follow the schema's
#' own, in the order given, so a database without the setting is built exactly
#' as before.
#'
#' A name must start with a letter and hold only letters, digits and
#' underscores. It may not be one the schema already uses for a column of any
#' of the database's tables, which functions such as `traits.use::join_taxa()`
#' add to the traits table, or for a field of a dataset's `metadata.yml`; nor
#' one of [traits_working_columns], which the build adds to the traits table
#' while processing it and would overwrite or drop. Names are checked
#' against the schema shipped with traits.build rather than the one being
#' built with, so a schema the columns have already been added to (see
#' [util_schema_add_traits_table_fields()]) can be passed again.
#'
#' @inheritParams util_trait_value_term_order
#'
#' @return Named character vector of descriptions, named by column, or an
#'   empty character vector when the setting is absent
#' @keywords internal
util_additional_traits_table_fields <- function(resource_metadata) {

  fields <- resource_metadata[["additional_traits_table_fields"]]

  if (is.null(fields) || (length(fields) == 1 && is.atomic(fields) && is.na(fields))) {
    return(character())
  }

  setting <- "`additional_traits_table_fields` in the `metadata` block of `config/metadata.yml`"

  is_description <- function(x) is.character(x) && length(x) == 1 && !is.na(x) && nzchar(trimws(x))

  if (!is.list(fields) || length(fields) == 0 || is.null(names(fields)) ||
      any(is.na(names(fields)) | names(fields) == "") ||
      !all(vapply(fields, is_description, logical(1)))) {
    stop(
      sprintf(
        "%s must map each column name to a description, such as `specimen_type: The kind of specimen measured.`",
        setting
      ),
      call. = FALSE
    )
  }

  fields <- unlist(fields)

  stop_with_names <- function(problem, names) {
    stop(
      sprintf("%s %s: %s", setting, problem, paste(sprintf("`%s`", unique(names)), collapse = ", ")),
      call. = FALSE
    )
  }

  if (anyDuplicated(names(fields))) {
    stop_with_names("names a column more than once", names(fields)[duplicated(names(fields))])
  }

  malformed <- names(fields)[!grepl("^[A-Za-z][A-Za-z0-9_]*$", names(fields))]
  if (length(malformed) > 0) {
    stop_with_names(
      "has names that do not start with a letter and hold only letters, digits and underscores",
      malformed
    )
  }

  # Names the build already gives a meaning to: a column of any table, since
  # joins such as `traits.use::join_taxa()` bring them into the traits table, a
  # field of a dataset's `metadata.yml`, or a working column of the build
  packaged <- get_schema()
  tables <- purrr::keep(packaged[["database"]][["elements"]], ~ identical(.x[["type"]], "table"))
  reserved <- c(
    unlist(lapply(tables, function(x) names(x[["elements"]])), use.names = FALSE),
    names(packaged[["metadata"]][["elements"]][["dataset"]][["values"]]),
    names(packaged[["metadata"]][["elements"]][["traits"]][["elements"]]),
    traits_working_columns
  )
  clashing <- names(fields)[names(fields) %in% reserved]
  if (length(clashing) > 0) {
    stop_with_names("has names the schema or the build already uses", clashing)
  }

  fields
}

#' Add a database's own traits table columns to the schema
#'
#' Adds the columns returned by [util_additional_traits_table_fields()] after
#' the schema's own columns of the `traits` and `excluded_data` tables, and as
#' fields allowed in the `dataset` block and on the `traits` entries of a
#' dataset's `metadata.yml`, each with its description. Everything that reads
#' these lists from the schema -- the columns the build keeps, the fields
#' [dataset_test()] allows, and the schema exported with the database -- then
#' includes them. Adding the same columns again changes nothing.
#'
#' @param schema Schema for traits.build, as returned by [get_schema()]
#' @param fields Named character vector of descriptions, named by column, as
#'   returned by [util_additional_traits_table_fields()]
#'
#' @return `schema`, with the columns added
#' @keywords internal
util_schema_add_traits_table_fields <- function(schema, fields) {

  for (v in names(fields)) {
    schema[["database"]][["elements"]][["traits"]][["elements"]][[v]] <- fields[[v]]
    schema[["database"]][["elements"]][["excluded_data"]][["elements"]][[v]] <- fields[[v]]
    schema[["metadata"]][["elements"]][["dataset"]][["values"]][[v]] <- fields[[v]]
    schema[["metadata"]][["elements"]][["traits"]][["elements"]][[v]] <- fields[[v]]
  }

  schema
}

#' Convert BibEntry object to a list
#'
#' @param bib BibEntry object
#'
#' @return List
util_bib_to_list <- function(bib) {

  # Read in file, convert to list, set key
  bib <- bib %>% unlist()

  if (!is.null(bib$author)) {
    bib$author <- paste(bib$author, collapse = " and ")
  }
  if (!is.null(bib$editor)) {
    bib$editor <- paste(bib$editor, collapse = " and ")
  }

  bib
}

#' Add an item to the end of a list
#'
#' @param my_list A list
#' @param to_append A list
#'
#' @return A list merged with an added item at the end
#' @examples  \dontrun{
#' util_append_to_list(as.list(dplyr::starwars)[c(1,2)], as.list(dplyr::starwars)[c(3,4)])
#' }
util_append_to_list <- function(my_list, to_append) {
  my_list[[length(my_list) + 1]] <- to_append
  my_list
}

# The names a dataset's data may have, in the order they are looked for
dataset_data_names <- c("data.csv", "data.parquet")


#' Find a dataset's data
#'
#' A dataset's data are held in `data.csv`, in `data.parquet`, or in a folder
#' `data.parquet/` whose `.parquet` files are read together (for example one
#' file per group of traits, so that a new group is a new file and the others
#' are left as they are). A dataset holds exactly one of these. Reading Parquet
#' needs the `nanoparquet` package.
#'
#' @param path Folder of the dataset, such as `"data/Falster_2003"`
#' @param must_exist Stop if the dataset has no data? If `FALSE`, `NA` is
#'   returned instead
#'
#' @return Path of the dataset's data file or folder
#' @export
#' @examples \dontrun{
#' dataset_data_file("data/Falster_2003")
#' }
dataset_data_file <- function(path, must_exist = TRUE) {

  found <- file.path(path, dataset_data_names)
  found <- found[file.exists(found)]

  if (length(found) > 1) {
    stop(
      sprintf(
        "%s holds both %s; a dataset's data are in one of them",
        path, paste(basename(found), collapse = " and ")
      ),
      call. = FALSE
    )
  }

  if (length(found) == 0) {
    if (!must_exist) return(NA_character_)
    stop(
      sprintf(
        "%s holds no data: expected one of %s",
        path, paste(dataset_data_names, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  found
}


#' Is this a Parquet file, or a folder of them?
#'
#' @param path A file or folder name
#'
#' @return `TRUE` for a name ending `.parquet`, or `.parquet/` for a folder
#' @noRd
util_is_parquet <- function(path) {
  grepl("\\.parquet[/\\\\]*$", path, ignore.case = TRUE)
}


#' Read a Parquet file, or every `.parquet` file in a folder, as one tibble
#'
#' The files of a folder are read in the order of their names and their rows
#' bound together; a column one file lacks is filled with `NA`. Factor columns
#' (a file written from R by arrow keeps them) are returned as text, as a csv's
#' would be. nanoparquet rather than arrow, because it has no system
#' dependencies and a small install; it reads every column type a dataset uses.
#'
#' @param path A `.parquet` file, or a folder of them
#'
#' @return A tibble
#' @noRd
util_read_parquet <- function(path) {

  util_require_package("nanoparquet", "to read Parquet files.")

  files <- if (dir.exists(path)) {
    sort(list.files(path, pattern = "\\.parquet$", full.names = TRUE, ignore.case = TRUE), method = "radix")
  } else {
    path
  }

  if (length(files) == 0) {
    stop(sprintf("%s holds no .parquet files", path), call. = FALSE)
  }

  files %>%
    lapply(function(f) tibble::as_tibble(nanoparquet::read_parquet(f))) %>%
    dplyr::bind_rows() %>%
    dplyr::mutate(dplyr::across(dplyr::where(is.factor), as.character))
}


#' Read a dataset's data
#'
#' Reads `data.csv` with each column's type guessed, as the build always has,
#' or Parquet (a file or a folder of them, see [dataset_data_file()]) with the
#' types stored in it. Either way `custom_R_code` then gets typed columns.
#'
#' @param path The dataset's data, as [dataset_data_file()] gives it
#'
#' @return A tibble
#' @noRd
util_read_data <- function(path) {

  if (util_is_parquet(path)) {
    util_read_parquet(path)
  } else {
    readr::read_csv(path, col_types = readr::cols(), guess_max = 100000, progress = FALSE)
  }
}


# Default name for a dataset's separate locations file, and the number of
# locations beyond which holding them in `metadata.yml` stops being reasonable
locations_file_default <- "locations.csv"
locations_file_suggest_at <- 1000


#' Is this `locations:` block a reference to a separate file?
#'
#' @param locations The `locations` element of a metadata list
#'
#' @return `TRUE` for a single string naming a `.csv` or `.parquet` file
#' @noRd
util_locations_is_file <- function(locations) {
  is.character(locations) &&
    length(locations) == 1 &&
    !is.na(locations) &&
    grepl("\\.(csv|parquet)$", locations, ignore.case = TRUE)
}


#' Read a dataset's locations from a separate csv or Parquet file
#'
#' A `locations:` block holding one entry per georeferenced record makes a
#' `metadata.yml` unreadable and unreviewable -- `AVH_2026` in `austraits.build`
#' reaches 162,469 locations and 487,518 lines (#263). Such a dataset can
#' instead name a file, `locations: locations.csv` or
#' `locations: locations.parquet`, kept beside `metadata.yml` and read from here.
#' Parquet keeps a large table small (#345); it needs the `nanoparquet` package.
#'
#' The file is read one column per location property, which is the shape
#' `austraits$locations %>% tidyr::spread(location_property, value)` returns and
#' the shape [metadata_add_locations()] is given. Every column is read as
#' character, matching what the yaml path is coerced to downstream and leaving
#' values exactly as they are written in the file.
#'
#' A rectangle has no way of saying that a location does not record a property
#' at all, which an inline `locations:` block says by simply not listing it. An
#' **empty cell** means exactly that -- this location does not record this
#' property -- and the property is absent for that location, as it would be in
#' the yaml. A cell holding **`.na`** is the same "recorded, but unknown" that
#' `.na` means in the yaml, and is kept as a location property with a missing
#' value. Nothing else is treated as missing, so a location genuinely named
#' `NA` survives being written out and read back. In a Parquet file a null cell
#' is an empty one, and every column is turned to text, as a csv's is read.
#'
#' @param file Name of the csv or Parquet file, relative to the metadata file
#' @param path Location of the metadata file
#'
#' @return A tibble, carrying the file it was read from as an attribute
#' @noRd
util_read_locations_file <- function(file, path) {

  full <- file.path(dirname(path), file)

  if (!file.exists(full)) {
    stop(
      sprintf(
        paste0(
          "%s declares `locations: %s`, but %s does not exist.\n",
          "  A `locations:` entry naming a .csv or .parquet file is read from that file, ",
          "which must sit beside `metadata.yml`."
        ),
        path, file, full
      ),
      call. = FALSE
    )
  }

  # `na = character()` so that neither an empty cell nor the string "NA" is
  # read as missing -- an empty cell means the property is absent for this
  # location, and `.na` means recorded but unknown. Both are handled in
  # `process_format_locations()`, which is where the distinction matters
  if (util_is_parquet(full)) {
    # Every column as text, and a null cell as an empty one, so that both kinds
    # of file reach `process_format_locations()` alike
    locations <- util_read_parquet(full) %>%
      dplyr::mutate(dplyr::across(dplyr::everything(), ~ dplyr::coalesce(as.character(.x), "")))
  } else {
    locations <- readr::read_csv(
      full,
      col_types = readr::cols(.default = readr::col_character()),
      na = character(),
      progress = FALSE
    )
  }

  if (!"location_name" %in% names(locations)) {
    stop(
      sprintf(
        paste0(
          "%s has no `location_name` column, so its rows cannot be matched to ",
          "the location names in the dataset's data.\n  Columns found: %s"
        ),
        full, paste(names(locations), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  duplicated_names <- unique(
    locations$location_name[duplicated(locations$location_name)]
  )

  if (length(duplicated_names) > 0) {
    stop(
      sprintf(
        "%s has %d duplicated `location_name`: %s",
        full, length(duplicated_names),
        paste(utils::head(duplicated_names, 5), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  attr(locations, "locations_file") <- file
  locations
}


#' Standardise a messy `collection_date` (or raw date) column
#'
#' Best-effort conversion of raw date values into the format
#' [dataset_test()]'s `collection_date`-parses check requires: a year
#' (`yyyy`), a year and month (`yyyy-mm`), or a full date (`yyyy-mm-dd`),
#' singly or as a `start/end` range. Meant to be called from a dataset's
#' `custom_R_code`, before `collection_date` is otherwise read in, e.g.:
#'
#' ```
#' custom_R_code: 'data %>% mutate(Date = util_parse_collection_date(Date))'
#' ```
#'
#' **What this deliberately will not touch**: a bare numeric date like
#' `01/02/2008`, seen *in isolation*, is genuinely ambiguous -- day-first or
#' month-first? -- and guessing wrong silently corrupts the data worse than
#' not guessing at all. Two things narrow that down first, though: (1) the
#' value's own two leading numbers -- `10/23/2021` can only be month-first,
#' since no month is `23` -- and only when that alone doesn't settle it, (2)
#' the rest of the column, on the view that a single source normally writes
#' dates one way (e.g. `9/14/2020` elsewhere rules out month `14`, settling
#' an otherwise-ambiguous `8/11/2020`). Real data can still mix conventions
#' *within* one column, though -- e.g. automated timestamps in month-first
#' order alongside hand-entered dates in day-first order -- so (1) is
#' checked per value, never overridden by (2), and if the column as a whole
#' disagrees with itself, (2) is not applied at all rather than picking a
#' side. Only once neither of those applies does a value come back
#' unchanged. Run [dataset_test()] again afterwards: whatever it still flags
#' under "Some date values are not parsing" needs a human decision, not a
#' better regex.
#'
#' **What it does handle**:
#' - Values already valid are passed through untouched
#' - A *named* month removes the day/month ambiguity regardless of which
#'   order it was written in, so `2-Sep-08`, `September 2, 2008`, `2 Sep
#'   2008` and similar all resolve safely
#' - A month name with no day (`Sep 2008`) resolves to the `yyyy-mm`
#'   resolution, not a fabricated day-1 date
#' - A plain numeric `d/m/y`-shaped date, resolved per-value or from the
#'   rest of the column as described above
#' - `mm-yyyy` (month first, the reverse of the schema's `yyyy-mm`) --
#'   unambiguous on its own, since a 4-digit year can't be mistaken for
#'   anything else
#' - A dot-separated `yy.mm.dd`/`yyyy.mm.dd`, confirmed (not assumed) by
#'   checking the middle component is a plausible month and the last a
#'   plausible day. A two-digit dotted date written day-first instead
#'   (`18.3.12`) can't be told apart from that by its values, so it needs
#'   `order = "dmy"`
#' - A dot-separated `d.m.yyyy` (`21.11.2019`), resolved like the `/` and `-`
#'   numeric dates above
#' - A compact `yyyymmdd` (`20190206`)
#' - A span of years written with a dash (`2019-2020` becomes `2019/2020`)
#' - A comma- or semicolon-separated list of dates (`Jan-98, Feb-98,
#'   Mar-98`), collapsed to the `first/last` range it covers (`1998-01/1998-03`)
#'   -- tried only once the value has failed to parse whole, so a comma
#'   *inside* one date (`September 2, 2008`) is never split on
#' - Excel's numeric serial dates (e.g. `39692`), distinguished from a bare
#'   4-digit year by digit count. A number that is really R's own day count
#'   (left behind when `ifelse()` strips a `Date` column's class) looks exactly
#'   like one and would be read decades too early -- pass the raw column to
#'   this function instead of converting it with `lubridate` first
#' - A trailing time-of-day is dropped, both `"yyyy-mm-ddTHH:MM:SSZ"` (ISO
#'   8601) and `"d/m/y HH:MM"` (e.g. a Google Forms timestamp column) --
#'   `collection_date` has no way to record a time, only the date
#' - A `start/end` range is split on `/` and each side parsed independently,
#'   *unless* the whole value already looks like a plain `d/m/y`-shaped date
#'   (in which case `/` is a date separator, not a range separator, and the
#'   rules above apply to the whole thing)
#' - `Date`/`POSIXct` columns (already parsed by `read_csv()`'s own type
#'   guessing before `custom_R_code` runs) are formatted directly, dropping
#'   any time-of-day component
#'
#' @param x A character, `Date`, or `POSIXct` vector of raw date values --
#'  the whole column at once, not one value at a time, since resolving a
#'  plain numeric date's order depends on seeing the rest of `x`
#' @param order Optional, `"dmy"` or `"mdy"`: the curator's own statement of
#'  which way round an all-numeric date is written, for when nothing in the
#'  column can settle it -- e.g. a single `4/07/2022`, or two-digit dotted
#'  dates like `18.3.12` (`d.m.yy`). It replaces the column-wide inference,
#'  but a value that settles its own order (e.g. `10/23/2021`, since no month
#'  is `23`) is still read that way. Converting a `custom_R_code` that called
#'  `lubridate::dmy()` or `lubridate::mdy()` is then a like-for-like swap
#' @param excel_origin Origin date for numeric Excel serial dates. The
#'  default (`1899-12-30`) is correct for a workbook built on Windows Excel;
#'  one built on old Mac Excel needs `1904-01-01` instead
#' @return Character vector the same length as `x`. Values already valid, or
#'  safely resolved to `yyyy`, `yyyy-mm` or `yyyy-mm-dd` (singly or as a
#'  `/`-delimited range), are returned in that form; anything left ambiguous
#'  or unrecognised is returned completely unchanged
#'
#' @examples
#' util_parse_collection_date(c(
#'   "2-Sep-08", "September 2, 2008", "Sep 2008", "39692",
#'   "2008-09-02/2008-09-03", "01/02/2008", "2020", NA
#' ))
#'
#' # the whole column is used to resolve a plain numeric date's order:
#' # `9/14/2020` can only be month-first, so `8/11/2020` is read the same way
#' util_parse_collection_date(c("8/11/2020 10:09", "9/14/2020 12:06"))
#'
#' # nothing in a lone `4/07/2022` says which way round it is, so say so:
#' util_parse_collection_date("4/07/2022", order = "dmy")
#' @export
util_parse_collection_date <- function(x, order = NULL, excel_origin = "1899-12-30") {

  if (!is.null(order)) {
    order <- match.arg(order, c("dmy", "mdy"))
  }

  if (inherits(x, "Date") || inherits(x, "POSIXt")) {
    return(format(x, "%Y-%m-%d"))
  }

  x <- as.character(x)
  x <- vapply(x, util_strip_time_of_day, character(1), USE.NAMES = FALSE)

  numeric_order <- if (!is.null(order)) order else util_infer_numeric_date_order(x)

  vapply(
    x,
    util_parse_collection_date_one,
    character(1),
    excel_origin = excel_origin,
    numeric_order = numeric_order,
    order = order,
    USE.NAMES = FALSE
  )
}


# Drop a trailing time-of-day from a datetime string, leaving just the date
# part -- `collection_date` has no way to record a time. Handles ISO 8601
# (`yyyy-mm-ddTHH:MM:SS[.ffffff]Z`) and a plain numeric date followed by a
# time (`d/m/y HH:MM[:SS][ AM|PM]`, e.g. a Google Forms timestamp column).
# Anything else is returned unchanged.
util_strip_time_of_day <- function(value) {
  if (is.na(value)) {
    return(value)
  }
  value <- sub(
    "^([0-9]{4}-[0-9]{2}-[0-9]{2})[T ][0-9]{1,2}:[0-9]{2}(:[0-9]{2})?(\\.[0-9]+)?Z?$",
    "\\1", value
  )
  value <- sub(
    "^([0-9]{1,2}[/-][0-9]{1,2}[/-][0-9]{2,4})\\s+[0-9]{1,2}:[0-9]{2}(:[0-9]{2})?\\s*([AaPp][Mm])?$",
    "\\1", value
  )
  value
}


# Does any value in `x` unambiguously reveal whether a plain numeric
# `_/_/_`-, `_-_-_`- or `_._.yyyy`-shaped date is day-first or month-first --
# i.e. does the first or second number exceed 12 anywhere, ruling out that
# slot being a month? All separators are pooled into one inference, on the
# view that this is a property of who/what recorded the dates, not of which
# punctuation a given row happens to use. A dotted date only counts with a
# 4-digit year: a two-digit dotted triple is read as `yy.mm.dd` unless the
# caller says otherwise, so it has no say here. Returns "dmy", "mdy", or
# `NULL` if nothing in `x` resolves it (or if values disagree, which
# shouldn't happen in a single column, and isn't trusted if it does).
util_infer_numeric_date_order <- function(x) {
  candidates <- x[!is.na(x) & grepl(
    "^[0-9]{1,2}([/-][0-9]{1,2}[/-][0-9]{2,4}|\\.[0-9]{1,2}\\.[0-9]{4})$", trimws(x)
  )]
  if (length(candidates) == 0) {
    return(NULL)
  }

  parts <- strsplit(trimws(candidates), "[/.-]")
  first <- vapply(parts, function(p) as.integer(p[1]), integer(1))
  second <- vapply(parts, function(p) as.integer(p[2]), integer(1))

  first_over_12 <- any(first > 12, na.rm = TRUE)
  second_over_12 <- any(second > 12, na.rm = TRUE)

  if (first_over_12 && !second_over_12) {
    return("dmy")
  }
  if (second_over_12 && !first_over_12) {
    return("mdy")
  }
  NULL
}


# Resolve a plain numeric date's two leading components (already parsed as
# integers, in the order they appear in the original string) plus its year
# string into `yyyy-mm-dd`. Shared by the `/`- and `-`-separated branches of
# util_parse_collection_date_one() below -- identical ambiguity, identical
# resolution, just a different separator. Returns `NA_character_` if the
# order can't be determined (self-disambiguation failed and `numeric_order`
# is `NULL`) or the resulting date doesn't exist on the calendar.
util_resolve_numeric_dmy_date <- function(first, second, year_str, numeric_order) {

  # This *specific* value can be self-disambiguating regardless of what the
  # rest of the column looks like: if exactly one of its own two leading
  # numbers exceeds 12, it can't be a month, so the order is settled without
  # needing column-wide agreement.
  order <-
    if (first > 12 && second <= 12) "dmy"
    else if (second > 12 && first <= 12) "mdy"
    else numeric_order

  if (is.null(order)) {
    return(NA_character_)
  }

  day <- if (order == "dmy") first else second
  month <- if (order == "dmy") second else first
  year <- util_expand_two_digit_year(year_str)
  if (is.na(day) || day < 1 || day > 31 || is.na(month) || month < 1 || month > 12 || is.na(year)) {
    return(NA_character_)
  }

  full_date <- sprintf("%d-%02d-%02d", year, month, day)
  if (!is.na(as.Date(full_date, format = "%Y-%m-%d"))) {
    return(full_date)
  }
  NA_character_
}


# One value's worth of `util_parse_collection_date()`'s logic. `numeric_order`
# ("dmy", "mdy", or NULL) is decided once, up front, for the *whole* column --
# the caller's `order` if given, otherwise `util_infer_numeric_date_order()`
# -- since a single value has no way to resolve its own ambiguity. `order` is
# passed through separately because one shape (a two-digit dotted triple) is
# only re-read on the caller's say-so, never on inference alone.
#
# A value that doesn't parse whole but holds a comma- or semicolon-separated
# list of dates (e.g. `Jan-98, Feb-98, Mar-98`, the months a collection
# spanned) is collapsed to the `first/last` range they cover. That is only
# tried *after* the whole value has failed, because a comma can also sit
# inside a single date -- `September 2, 2008` split on its comma would read
# `September 2` as 2002.
util_parse_collection_date_one <- function(value, excel_origin, numeric_order = NULL, order = NULL) {

  parsed <- util_parse_collection_date_single(value, excel_origin, numeric_order, order)

  if (is.na(parsed) || util_collection_date_is_valid(parsed) || !grepl("[,;]", parsed)) {
    return(parsed)
  }

  items <- trimws(strsplit(parsed, "[,;]")[[1]])
  items <- items[nzchar(items)]
  items_parsed <- vapply(
    items, util_parse_collection_date_single, character(1),
    excel_origin = excel_origin, numeric_order = numeric_order, order = order,
    USE.NAMES = FALSE
  )
  if (length(items_parsed) == 0 || anyNA(items_parsed) ||
      !all(util_collection_date_is_valid(items_parsed))) {
    return(parsed)
  }

  # Every item is a valid `yyyy[-mm[-dd]]` (or a range of two), and those sort
  # correctly as plain strings, so the span is just the smallest and largest
  # endpoint
  endpoints <- unlist(strsplit(items_parsed, "/", fixed = TRUE))
  if (".na" %in% endpoints) {
    return(parsed)
  }
  span <- unique(c(min(endpoints), max(endpoints)))
  paste(span, collapse = "/")
}


util_parse_collection_date_single <- function(value, excel_origin, numeric_order = NULL, order = NULL) {

  if (is.na(value) || !nzchar(trimws(value))) {
    return(NA_character_)
  }

  value <- trimws(value)

  if (util_collection_date_is_valid(value)) {
    return(value)
  }

  # A span of years written with a dash (`2019-2020`) rather than the schema's
  # `/`. Two 4-digit years can't be read as anything else.
  if (grepl("^[0-9]{4}\\s*-\\s*[0-9]{4}$", value)) {
    years <- as.integer(strsplit(gsub("\\s", "", value), "-", fixed = TRUE)[[1]])
    if (years[2] >= years[1]) {
      return(paste(years, collapse = "/"))
    }
    return(value)
  }

  # An unambiguous `mm-yyyy` (month first, dash, 4-digit year) -- the
  # reverse of the schema's `yyyy-mm`. A 4-digit year in the second slot
  # rules out any other reading, so this needs no column-wide context.
  if (grepl("^[0-9]{1,2}-[0-9]{4}$", value)) {
    date_parts <- strsplit(value, "-", fixed = TRUE)[[1]]
    month <- suppressWarnings(as.integer(date_parts[1]))
    if (!is.na(month) && month >= 1 && month <= 12) {
      return(sprintf("%s-%02d", date_parts[2], month))
    }
    return(value)
  }

  # A dot-separated `d.m.yyyy` (e.g. Lequerica_Tamara_2025's `21.11.2019`) is
  # the `/`- and `-`-separated numeric date again with different punctuation,
  # and is resolved the same way. A two-digit dotted triple is less settled:
  # Doyle_2023 writes `yy.mm.dd` (`19.08.20`), Bloomfield_2018 writes `d.m.yy`
  # (`18.3.12`), and nothing in the values tells the two apart -- so it is
  # only read as day/month-first when the caller passed `order`, and as
  # `yy.mm.dd` (just below) otherwise.
  if (grepl("^[0-9]{1,2}\\.[0-9]{1,2}\\.[0-9]{4}$", value) ||
      (!is.null(order) && grepl("^[0-9]{1,2}\\.[0-9]{1,2}\\.[0-9]{2}$", value))) {
    date_parts <- strsplit(value, ".", fixed = TRUE)[[1]]
    resolved <- util_resolve_numeric_dmy_date(
      as.integer(date_parts[1]), as.integer(date_parts[2]), date_parts[3], numeric_order
    )
    if (!is.na(resolved)) {
      return(resolved)
    }
    return(value)
  }

  # A dot-separated `yy.mm.dd` or `yyyy.mm.dd`. Confirmed (not just assumed)
  # by checking the middle component is a plausible month (<=12) and the
  # last is a plausible day (<=31) -- if the shape doesn't fit that specific
  # order, this is left alone rather than guessed at.
  if (grepl("^[0-9]{2,4}\\.[0-9]{1,2}\\.[0-9]{1,2}$", value)) {
    date_parts <- suppressWarnings(as.integer(strsplit(value, ".", fixed = TRUE)[[1]]))
    year_part <- date_parts[1]; month <- date_parts[2]; day <- date_parts[3]
    if (!anyNA(c(year_part, month, day)) && month >= 1 && month <= 12 && day >= 1 && day <= 31) {
      year <- util_expand_two_digit_year(as.character(year_part))
      if (!is.na(year)) {
        full_date <- sprintf("%d-%02d-%02d", year, month, day)
        if (!is.na(as.Date(full_date, format = "%Y-%m-%d"))) {
          return(full_date)
        }
      }
    }
    return(value)
  }

  # A plain `d-m-y`-shaped date (dash, no named month), structurally
  # identical to the `/`-separated case just below -- just a different
  # separator. `Coates_2024`'s `date_standardised` column is exclusively this
  # shape (its raw `date` column is the `/`-separated equivalent below,
  # zero-padded and re-punctuated upstream of `data.csv`), and mixes
  # self-disambiguating values (e.g. `28-11-2021`) with ones that need the
  # rest of the column to resolve (e.g. `05-01-2022`).
  if (grepl("^[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}$", value)) {
    date_parts <- as.integer(strsplit(value, "-", fixed = TRUE)[[1]])
    resolved <- util_resolve_numeric_dmy_date(date_parts[1], date_parts[2], as.character(date_parts[3]), numeric_order)
    if (!is.na(resolved)) {
      return(resolved)
    }
    return(value)
  }

  # A plain `d/m/y`-shaped date (no named month) is ambiguous on its own,
  # and that ambiguity applies to the whole value, not to "is `/` a range
  # separator here?" -- so this check comes before the range-splitting
  # attempt below. Real datasets do mix conventions row to row -- Coates_2024's
  # raw `date` column has automated camera-trap timestamps in month-first
  # order alongside hand-entered dates in day-first order in the *same*
  # column -- so column-wide agreement would wrongly hold a self-disambiguating
  # value hostage to unrelated rows; see util_resolve_numeric_dmy_date().
  if (grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{2,4}$", value)) {
    date_parts <- as.integer(strsplit(value, "/", fixed = TRUE)[[1]])
    resolved <- util_resolve_numeric_dmy_date(date_parts[1], date_parts[2], as.character(date_parts[3]), numeric_order)
    if (!is.na(resolved)) {
      return(resolved)
    }
    return(value)
  }

  if (grepl("/", value, fixed = TRUE)) {
    parts <- strsplit(value, "/", fixed = TRUE)[[1]]
    if (length(parts) == 2) {
      fixed_parts <- vapply(
        parts, util_parse_collection_date_single, character(1),
        excel_origin = excel_origin, numeric_order = numeric_order, order = order
      )
      if (!anyNA(fixed_parts) && all(vapply(fixed_parts, util_collection_date_is_valid, logical(1)))) {
        return(paste(fixed_parts, collapse = "/"))
      }
    }
    return(value)
  }

  # A compact `yyyymmdd` (e.g. Arnold_2021's `20190206`), checked before the
  # Excel serial rule below would claim it: a serial for any real collection
  # date has 5 digits, so 8 digits starting with a plausible century can't be
  # one. Checked against the real calendar, not just its shape.
  if (grepl("^(18|19|20)[0-9]{6}$", value)) {
    full_date <- sprintf("%s-%s-%s", substr(value, 1, 4), substr(value, 5, 6), substr(value, 7, 8))
    if (!is.na(as.Date(full_date, format = "%Y-%m-%d"))) {
      return(full_date)
    }
    return(value)
  }

  # Excel serial date: a purely numeric string that isn't a plausible bare
  # year (exactly 4 digits) is almost certainly a spreadsheet serial number,
  # not a year -- e.g. `39692`, not `2008`
  if (grepl("^[0-9]+$", value) && nchar(value) != 4) {
    serial <- suppressWarnings(as.numeric(value))
    parsed <- if (!is.na(serial)) as.Date(serial, origin = excel_origin) else NA
    if (!is.na(parsed)) {
      return(format(parsed, "%Y-%m-%d"))
    }
    return(value)
  }

  # From here on, only attempt a guess when a *named* month makes the
  # day/month order unambiguous regardless of who wrote it or in what
  # locale -- a purely numeric date with no name to anchor it is exactly
  # the ambiguous case this function refuses to guess at.
  #
  # This is done with explicit string surgery below rather than handed to
  # `lubridate::parse_date_time(orders = c("dmy", "mdy", "ymd"))`, because
  # that genuinely gives wrong answers for exactly this kind of input: it
  # reuses digits from a *single* token to fill more than one date
  # component when the string has fewer separate tokens than the order
  # template expects, e.g. `parse_date_time("Sep 2008", orders = "mdy")`
  # returns 2008-09-**20** (day fabricated from within "2008"), and
  # `parse_date_time("2008-Sep-02", orders = "dmy")` returns **2002-08-20**
  # -- both silently wrong, not `NA`, so there is no failure mode to catch.
  month_match <- util_extract_month_name(value)
  if (is.null(month_match)) {
    return(value)
  }

  numbers <- regmatches(value, gregexpr("[0-9]+", value))[[1]]

  if (length(numbers) == 0) {
    return(value)
  }

  if (length(numbers) == 1) {
    year <- util_expand_two_digit_year(numbers[1])
    if (is.na(year)) {
      return(value)
    }
    return(sprintf("%d-%s", year, month_match$month))
  }

  if (length(numbers) == 2) {
    is_four_digit <- nchar(numbers) == 4

    if (sum(is_four_digit) == 1) {
      year_str <- numbers[is_four_digit]
      day_str <- numbers[!is_four_digit]
    } else if (sum(is_four_digit) == 0) {
      # Neither token unambiguously reads as a 4-digit year (both are the
      # short kind that could be a day or a 2-digit year). The only such
      # shape actually seen in practice is `d-Mon-yy` (e.g. `2-Sep-08`), so
      # fall back to position: whichever number is written after the month
      # name is the year, whichever is before it is the day.
      number_starts <- as.integer(gregexpr("[0-9]+", value)[[1]])
      is_after_month <- number_starts > month_match$end
      if (sum(is_after_month) != 1) {
        return(value)
      }
      year_str <- numbers[is_after_month]
      day_str <- numbers[!is_after_month]
    } else {
      return(value)
    }

    day <- suppressWarnings(as.integer(day_str))
    if (is.na(day) || day < 1 || day > 31) {
      return(value)
    }

    year <- if (nchar(year_str) == 4) as.integer(year_str) else util_expand_two_digit_year(year_str)

    full_date <- sprintf("%d-%s-%02d", year, month_match$month, day)
    if (!is.na(as.Date(full_date, format = "%Y-%m-%d"))) {
      return(full_date)
    }
    return(value)
  }

  # 3+ leftover numbers alongside a month name isn't a shape this function
  # knows how to interpret safely
  value
}


# Month names/abbreviations (English only) mapped to "01".."12"
month_number_by_name <- stats::setNames(
  sprintf("%02d", rep(1:12, 2)),
  tolower(c(month.name, month.abb))
)


# Find the first month name/abbreviation in `value` as a whole word
# (case-insensitive). Returns `NULL` if there isn't one, otherwise the
# 2-digit month number and the match's start/end character positions (used
# to tell whether a number token sits before or after the month name).
util_extract_month_name <- function(value) {
  pattern <- paste0("(?i)\\b(", paste(names(month_number_by_name), collapse = "|"), ")\\b")
  m <- regexpr(pattern, value, perl = TRUE)
  if (m == -1) {
    return(NULL)
  }
  matched_text <- tolower(regmatches(value, m))
  list(
    month = month_number_by_name[[matched_text]],
    start = as.integer(m),
    end = as.integer(m) + attr(m, "match.length") - 1L
  )
}


# Expand a 1-2 digit year to 4 digits (the POSIX/glibc convention: 00-68 ->
# 2000-2068, 69-99 -> 1969-1999), or pass a plausible 4-digit year through
# unchanged. Anything else (more or fewer digits) returns `NA`.
util_expand_two_digit_year <- function(year_str) {
  n <- nchar(year_str)
  year <- suppressWarnings(as.integer(year_str))
  if (is.na(year)) {
    return(NA_integer_)
  }
  if (n == 4) {
    return(year)
  }
  if (n %in% c(1, 2)) {
    return(if (year <= 68) 2000L + year else 1900L + year)
  }
  NA_integer_
}


# Top-level blocks of a `metadata.yml`, in the order `write_metadata()` writes
# them. Also used by `util_read_yaml_chunked()` to find where a block ends.
metadata_blocks <- c(
  "source", "contributors", "dataset", "identifiers", "locations", "contexts",
  "traits", "substitutions", "taxonomic_updates", "exclude_observations",
  "questions"
)


#' Read a `metadata.yml`, parsing a very large `locations:` block in chunks
#'
#' `yaml::read_yaml()` costs roughly O(n^2) in the number of *container* nodes
#' a document contains -- not in its size. A flat sequence of 40,000 scalars
#' parses in 0.02s; the 40,000-entry map of maps that a `locations:` block is
#' takes 20s. Datasets compiled from per-record georeferenced occurrences
#' generate one location per record, so this bites hard: `AVH_2026` in
#' `austraits.build` has 162,469 locations and took 911s to read (#263).
#'
#' The cost is per *parse call*, so this lifts the `locations:` body out of the
#' file, parses the (now small) remainder normally, and parses the body in
#' chunks of `chunk` entries. Every chunk still goes through the same YAML
#' parser, so nothing about how the file is interpreted changes -- on `AVH_2026`
#' this reads the same 162,469 locations in 1.7s.
#'
#' Anything unexpected about the file's structure, and any error from a chunk,
#' falls back to parsing the whole file with `yaml::read_yaml()`. The fast path
#' can therefore only ever be slower than the plain one, never disagree with it,
#' and a genuinely malformed file still reports the real parser's error against
#' the real line numbers.
#'
#' @param path Location of the metadata file
#' @param chunk Number of `locations:` entries to parse per call
#' @param threshold Minimum number of entries before chunking is worth its
#'  overhead. Below this the plain parser is used.
#'
#' @return A list, as `yaml::read_yaml()` returns
#' @noRd
util_read_yaml_chunked <- function(path, chunk = 500L, threshold = 1000L) {

  plain <- function() yaml::read_yaml(path)

  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)

  # A `locations:` block with its entries on following lines. Anything else --
  # absent, `locations: .na`, more than one -- is not the case we optimise.
  opens <- which(lines == "locations:")
  if (length(opens) != 1L) return(plain())

  # The block runs to the next top-level block. Anchoring on the known block
  # names rather than on "any unindented line" matters: `custom_R_code` holds
  # arbitrary R, whose lines are frequently unindented.
  starts_block <- grep(
    paste0("^(", paste(metadata_blocks, collapse = "|"), "):"), lines
  )
  following <- starts_block[starts_block > opens]
  last <- if (length(following) > 0) following[1] - 1L else length(lines)
  if (last <= opens) return(plain())

  body <- lines[(opens + 1L):last]
  entries <- grep("^  [^ ]", body)

  # Only chunk a block that is unambiguously a map of locations: enough entries
  # to be worth it, every line indented into the block, and every entry a
  # mapping key. The last test is what keeps sequence-valued blocks out --
  # `taxonomic_updates:` writes `- find:` at indent 0 with its remaining keys at
  # indent 2, so its continuation lines would otherwise read as entry starts and
  # chunk boundaries would fall inside an entry.
  worth_it <- length(entries) >= threshold &&
    all(grepl("^(\\s*$|  )", body)) &&
    all(grepl("^  [^ #-].*:", body[entries]))
  if (!worth_it) return(plain())

  breaks <- seq(1L, length(entries), by = chunk)

  out <- try(
    {
      parsed <- yaml::yaml.load(
        paste(lines[-((opens + 1L):last)], collapse = "\n")
      )

      chunks <- vector("list", length(breaks))
      for (i in seq_along(breaks)) {
        from <- entries[breaks[i]]
        to <- if (breaks[i] + chunk <= length(entries)) {
          entries[breaks[i] + chunk] - 1L
        } else {
          length(body)
        }
        # Dedent by one level so each chunk is a document in its own right
        chunks[[i]] <- yaml::yaml.load(
          paste(sub("^  ", "", body[from:to]), collapse = "\n")
        )
      }
      parsed$locations <- unlist(chunks, recursive = FALSE)
      parsed
    },
    silent = TRUE
  )

  # Every entry accounted for, or we did not understand the file after all
  if (inherits(out, "try-error") || length(out$locations) != length(entries)) {
    return(plain())
  }

  out
}


#' Trim the quotes and white space around `custom_R_code`
#'
#' @param txt The `custom_R_code` field, as written
#'
#' @return The code, or file name, without them
#' @noRd
util_custom_code_trim <- function(txt) {
  stringi::stri_trim_both(txt, "[^'\"\\ \\n]", negate = FALSE)
}


#' Does `custom_R_code` name a file?
#'
#' `custom_R_code: custom_R_code.R` names an R file beside `metadata.yml`, read
#' in place of code written inline (#345). A name is a single word, with no
#' white space, ending `.R`; inline code is never that.
#'
#' @param txt The `custom_R_code` field, as written
#'
#' @return `TRUE` if it names a file
#' @noRd
util_custom_code_is_file <- function(txt) {
  is.character(txt) &&
    length(txt) == 1 &&
    !is.na(txt) &&
    grepl("^[^\\s'\"]+\\.[Rr]$", util_custom_code_trim(txt), perl = TRUE)
}


#' Read `custom_R_code` from a file
#'
#' The code is kept as written, line breaks and comments included, and carries
#' the file name as an attribute: [process_custom_code()] then parses it as it
#' is, rather than squashing it onto one line as it does code written inline, and
#' [write_metadata()] writes the file name back rather than the code.
#'
#' @param file Name of the R file, relative to the metadata file
#' @param path Location of the metadata file
#'
#' @return The code, a single string, with attribute `custom_R_code_file`
#' @noRd
util_read_custom_code_file <- function(file, path) {

  file <- util_custom_code_trim(file)
  full <- file.path(dirname(path), file)

  if (!file.exists(full)) {
    stop(
      sprintf(
        paste0(
          "%s declares `custom_R_code: %s`, but %s does not exist.\n",
          "  A `custom_R_code` entry naming a .R file is read from that file, ",
          "which is named relative to `metadata.yml`."
        ),
        path, file, full
      ),
      call. = FALSE
    )
  }

  code <- paste(readLines(full, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  attr(code, "custom_R_code_file") <- file
  code
}


#' Read in a `metadata.yml` file for a study
#'
#' A dataset's `locations:` may either list the locations inline, or name a csv
#' or Parquet file beside `metadata.yml` -- `locations: locations.csv` -- which
#' is read in its place and returned as a tibble. Likewise either reference list
#' in `source:` -- `source` or `secondary` -- may name a `.yml` or `.bib` file,
#' which is read in its place (see [util_flatten_sources()]), and
#' `custom_R_code` may name an R file -- `custom_R_code: custom_R_code.R` --
#' whose code is read in its place, as written. The name must have no spaces,
#' so that it cannot be mistaken for inline code.
#'
#' @param path Location of the metadata file
#' @importFrom rlang .data
#'
#' @export
read_metadata <- function(path) {

  data <- util_read_yaml_chunked(path)

  if (util_locations_is_file(data[["locations"]])) {
    data[["locations"]] <- util_read_locations_file(data[["locations"]], path)
  }

  if (is.list(data[["source"]])) {
    data[["source"]] <- util_read_sources_files(data[["source"]], path)
  }

  # We want to preserve formatting in custom R code
  # but `read_yaml` loses it
  # So read in as text, if not empty
  if (!is.na(data$dataset$custom_R_code)) {
    # Read in again, extracting custom R code

    data2 <- readLines(path, encoding = "UTF-8")

    code_start <- grep("  custom_R_code:", data2, fixed = TRUE)
    code_end <- grep("  collection_date:", data2, fixed = TRUE)[1] - 1

    data$dataset$custom_R_code <-
      data2[code_start:code_end] %>%
      gsub("custom_R_code:", "", ., fixed = TRUE) %>%
      paste(collapse = "\n")

    if (util_custom_code_is_file(data$dataset$custom_R_code)) {
      data$dataset$custom_R_code <-
        util_read_custom_code_file(data$dataset$custom_R_code, path)
    }
  }

  data
}


#' Read the `metadata.yml` file for specified `dataset_id`
#'
#' @inheritParams metadata_path_dataset_id
#'
#' @return A list with contents of metadata for specified `dataset_id`
read_metadata_dataset <- function(dataset_id, path_data = "data") {
  dataset_id %>%
    metadata_path_dataset_id(path_data = path_data) %>%
    read_metadata()
}


#' Write `metadata.yml` for a study
#'
#' Write `metadata.yml` file with custom R code formatted to allow line breaks.
#'
#' @param data `austraits` metadata object (a list)
#' @param path Location where the metadata file is to be written to
#' @param style_code Should the R code be styled?
#'
#' @rdname write_metadata
#' @importFrom rlang .data
#' @importFrom styler style_text
#' @export
#' @examples
#' \dontrun{
#' f <- "data/Falster_2003/metadata.yml"
#' data <- read_metadata(f)
#' write_metadata(data, f)
#' }
write_metadata <- function(data, path, style_code = FALSE) {

  y <- data
  # Code read from a file is left in it, and referred to by name
  code_file <- attr(data$dataset$custom_R_code, "custom_R_code_file")
  y$dataset$custom_R_code <- if (is.null(code_file)) NA else code_file

  # For metadata files that don't yet include "identifiers", add before writing file
  if (!"identifiers" %in% names(y)) {
    y["identifiers"] <- NA
  }

  # Locations held in a separate csv or Parquet file are written back to it,
  # and referred to from the yaml by name rather than inlined
  if (is.data.frame(y[["locations"]])) {
    file <- attr(y[["locations"]], "locations_file")
    if (is.null(file)) file <- locations_file_default

    # `na = ""`, matching how the file is read: an empty cell is a property
    # this location does not record
    if (util_is_parquet(file)) {
      util_require_package("nanoparquet", "to write Parquet files.")
      nanoparquet::write_parquet(
        y[["locations"]] %>%
          dplyr::mutate(dplyr::across(dplyr::everything(), ~ dplyr::coalesce(as.character(.x), ""))),
        file.path(dirname(path), file)
      )
    } else {
      readr::write_csv(
        y[["locations"]], file.path(dirname(path), file), na = ""
      )
    }
    y[["locations"]] <- file
  }

  # Reference lists read from a separate file are written back to it, and
  # referred to by name
  for (type in intersect(c("source", "secondary"), names(y[["source"]]))) {
    if (!is.null(attr(y[["source"]][[type]], "sources_file"))) {
      y[["source"]][[type]] <- util_write_sources_file(y[["source"]][[type]], path)
    }
  }

  y <- y[metadata_blocks]


  txt <- yaml::as.yaml(y, column.major = FALSE, indent = 2) %>%
    gsub(": ~", ":", ., fixed = TRUE)


  # Reinsert custom R code, unless it is held in a file
  if (is.null(code_file) && !is.na(data$dataset$custom_R_code)) {

    code <- data$dataset$custom_R_code
    code <- stringr::str_trim(code, side = "left")

    if (style_code)
      code <- code %>% suppressWarnings(styler::style_text(transformers = .data$tidyverse_style(strict = TRUE)))

    txt <- gsub("custom_R_code: .na", code %>% paste(collapse = "\n") %>%
                  paste0("custom_R_code: ", .), txt, fixed = TRUE)
  }

  if (!stringr::str_sub(txt, nchar(txt)) == "\n")
    txt <- c(txt, "\n")

  file <- file(path, "w", encoding = "UTF-8")
  on.exit(close(file))
  cat(txt, file = file)
}


#' Write the YAML representation of `metadata.yml` for specified `dataset_id` to
#' file `data/dataset_id/metadata.yml`
#'
#' @inheritParams metadata_path_dataset_id
#' @param metadata Metadata file
#'
#' @return A yaml file
write_metadata_dataset <- function(metadata, dataset_id) {
  write_metadata(metadata, dataset_id %>% metadata_path_dataset_id())
}


#' Format a tree structure from a vector
#'
#' `create_tree_branch()` is used to create a tree structure to show how things
#' are related. In AusTraits, this is used in the vignettes to show the file
#' structure of the repository and also to show the different components of the
#' AusTraits database.
#'
#' @param x Vector of terms
#' @param title Name of branch
#' @param prefix Specifies the amount of indentation
#'
#' @return Vector of character strings for the tree structure
create_tree_branch <- function(x, title, prefix = "") {
  c(
    sprintf("%s%s", prefix, title),
    sprintf(
      "%s%s %s", prefix,
      c(rep("\u251c\u2500\u2500", length(x) - 1), "\u2514\u2500\u2500"),
      x
    )
  )
}

# Renaming and re-exporting austraits functions to ensure old scripts still work

#' Convert a list with single entries to dataframe
#'
#' @description
#' `r lifecycle::badge("deprecated")`
#'
#' @param my_list A list with single entries
#' @return A tibble with two columns
#' @export
#' @examples \dontrun{
#' util_list_to_df1(as.list(dplyr::starwars)[2])
#' }
util_list_to_df1 <- function(my_list) {
  lifecycle::deprecate_warn("1.0.0", "util_list_to_df1()", "traits.use::convert_list_to_df1()")
  traits.use::convert_list_to_df1(my_list)
}

#' @importFrom traits.use convert_list_to_df1
#' @export
traits.use::convert_list_to_df1

#' Convert a list of lists to dataframe
#'
#' @description
#' Convert a list of lists to dataframe; requires that every list have same named elements.
#'
#' `r lifecycle::badge("deprecated")`
#'
#' @param my_list A list of lists to dataframe
#' @param as_character A logical value, indicating whether the values are read as character
#' @param on_empty Value to return if my_list is NULL, NA or is length == 0, default = NA
#'
#' @export
#' @examples util_list_to_df2(util_df_to_list(dplyr::starwars))
util_list_to_df2 <- function(my_list, as_character = TRUE, on_empty = NA) {
  lifecycle::deprecate_warn("1.0.0", "util_list_to_df2()", "traits.use::convert_list_to_df2()")
  traits.use::convert_list_to_df2(my_list, as_character, on_empty)
}

#' @importFrom traits.use convert_list_to_df2
#' @export
traits.use::convert_list_to_df2

#' Convert dataframe to list
#'
#' @description
#' Convert a dataframe to a named list, useful when converting to yaml.
#'
#' `r lifecycle::badge("deprecated")`
#'
#' @param df A dataframe
#' @return A (yaml) list
#' @export
#' @examples util_df_to_list(dplyr::starwars)
util_df_to_list <- function(df) {
  lifecycle::deprecate_warn("1.0.0", "util_df_to_list()", "traits.use::convert_df_to_list()")
  traits.use::convert_df_to_list(df)
}

#' @importFrom traits.use convert_df_to_list
#' @export
traits.use::convert_df_to_list

#' Combine all the AusTraits studies into the compiled AusTraits database
#'
#' @description
#' `build_combine` compiles all the loaded studies into a single AusTraits
#' database object as a large list.
#'
#' `r lifecycle::badge("deprecated")`
#'
#' @param ... Arguments passed to other functions
#' @param d List of all the AusTraits studies
#'
#' @return AusTraits compilation database as a large list
#' @importFrom rlang .data
#' @export
build_combine <- function(..., d = list(...)) {
  lifecycle::deprecate_warn("1.0.0", "build_combine()", "traits.use::bind_databases()")
  # The shim pointed users at `bind_databases()` but called
  # `convert_df_to_list()`, and passed the studies twice -- once through `...`
  # and again as `d`, which `d = list(...)` had already collected. So it
  # returned nonsense for anyone who followed the deprecation notice.
  traits.use::bind_databases(databases = d)
}

#' @importFrom traits.use bind_databases
#' @export
traits.use::bind_databases

# The dataset report's plots. traits.build kept its own copies until
# traits.use#21; re-exported so `traits.build::plot_trait_distribution_jitter()`
# and friends, as austraits.build's report calls them, keep working.

#' @importFrom traits.use plot_trait_distribution
#' @export
traits.use::plot_trait_distribution

#' @importFrom traits.use plot_trait_distribution_jitter
#' @export
traits.use::plot_trait_distribution_jitter

#' @importFrom traits.use plot_categorical_trait_distribution
#' @export
traits.use::plot_categorical_trait_distribution

#' @importFrom traits.use flatten_database
#' @export
traits.use::flatten_database

#' Create a single combined table from a database
#'
#' Joins the relational tables of a built database into one wide table, by
#' calling [traits.use::flatten_database()].
#'
#' Wenk et al. 2024 (*Ecological Informatics* 83:102773) presents
#' `database_create_combined_table` as the route to the combined table, but it
#' was only ever assigned here and never exported, so the published workflow
#' could not be followed. The paper is the public specification of this
#' workflow, so the name it documents resolves.
#'
#' This is a thin pass-through rather than a reimplementation on purpose. The
#' joins it relies on are eight functions totalling ~264 lines in `traits.use`,
#' and querying a built compilation is that package's job -- this one builds
#' the database. Arguments are passed straight through so the defaults have a
#' single definition.
#'
#' Note that `traits.use` is currently in `Depends`. When it moves to `Suggests`
#' this needs a `util_require_package("traits.use", ...)` guard, as does
#' [build_combine()] -- see #225.
#'
#' @param database A built database object
#' @param ... Further arguments passed to [traits.use::flatten_database()],
#' such as `format`, `vars` and `include_description`
#'
#' @return A single wide table combining the database's relational tables
#' @export
database_create_combined_table <- function(database, ...) {
  traits.use::flatten_database(database, ...)
}

#' Check `collection_date` values against the standard formats
#'
#' A value is valid when it is one ISO 8601 date -- `yyyy`, `yyyy-mm` or
#' `yyyy-mm-dd` -- or a range of two such dates separated by a `/` whose start
#' is not after its end. Each date must exist in the calendar and fall between
#' 1700 and today. Nothing else is: no surrounding whitespace, no other
#' separators and no time of day. In particular not `unknown/yyyy` or
#' `.na/yyyy`, which the build writes as the year alone, `yyyy`
#' (see [util_drop_unknown_collection_date_start()]).
#'
#' Each distinct value is checked once, so the cost follows the number of
#' distinct dates rather than the number of records.
#'
#' @param x Vector of `collection_date` values
#'
#' @return Logical vector the length of `x`, `NA` where `x` is `NA`
#' @noRd
util_collection_date_is_valid <- function(x) {
  x <- as.character(x)
  values <- unique(x[!is.na(x)])
  valid <- util_collection_date_values_valid(values)
  valid[match(x, values)]
}

#' Write `unknown/yyyy` and `.na/yyyy` `collection_date` values as `yyyy`
#'
#' A range with an unknown start says no more than its end does, so the end
#' alone is kept. `.na` here is the literal text: only a whole field of `.na`
#' is read as missing. The end may be any one `yyyy`, `yyyy-mm` or
#' `yyyy-mm-dd` date; anything else is left as it is, for `dataset_test()`
#' to report.
#'
#' @param x Vector of `collection_date` values
#'
#' @return `x`, with those values replaced by their end date
#' @noRd
util_drop_unknown_collection_date_start <- function(x) {
  sub("^(unknown|\\.na)/([0-9]{4}(-[0-9]{2}){0,2})$", "\\2", x)
}

#' Check distinct `collection_date` values, all at once
#'
#' The rules of [util_collection_date_is_valid()], applied to the whole vector
#' in one pass.
#'
#' @param values Character vector, without `NA`
#' @return Logical vector the length of `values`
#' @noRd
util_collection_date_values_valid <- function(values) {
  if (length(values) == 0) return(logical(0))

  # `strsplit()` drops an empty trailing piece, so `2020/` would pass as a
  # single date if the separators were not counted separately
  n_separators <- nchar(gsub("[^/]", "", values))
  n_parts <- lengths(strsplit(values, "/", fixed = TRUE))
  shape_ok <- n_separators <= 1 & n_parts == n_separators + 1

  is_range <- n_separators == 1
  start <- util_collection_date_bounds(ifelse(is_range, sub("/.*$", "", values), values))
  end <- util_collection_date_bounds(ifelse(is_range, sub("^.*/", "", values), values))

  shape_ok & start$ok & (!is_range | (end$ok & start$first <= end$last)) %in% TRUE
}

#' First and last day covered by each `yyyy`, `yyyy-mm` or `yyyy-mm-dd` date
#'
#' @param values Character vector
#' @return List of `ok`, `FALSE` where a value is not one of those forms, is not
#'   a real date, or falls outside 1700 to today, and Date vectors `first` and
#'   `last`, `NA` where `ok` is `FALSE`
#' @noRd
util_collection_date_bounds <- function(values) {
  precision <- nchar(values)
  form_ok <- grepl("^[0-9]{4}(-[0-9]{2}(-[0-9]{2})?)?$", values)

  first <- as.Date(
    ifelse(precision == 4, paste0(values, "-01-01"), ifelse(precision == 7, paste0(values, "-01"), values)),
    format = "%Y-%m-%d"
  )
  ok <- form_ok & !is.na(first) & first >= as.Date("1700-01-01") & first <= Sys.Date()
  ok <- ok %in% TRUE
  first[!ok] <- NA

  # The day before the first of the next year or month
  year <- as.integer(format(first, "%Y"))
  month <- as.integer(format(first, "%m"))
  next_start <- as.Date(ifelse(
    precision == 4, sprintf("%04d-01-01", year + 1L),
    sprintf("%04d-%02d-01", year + (month == 12L), month %% 12L + 1L)
  ), format = "%Y-%m-%d")
  last <- ifelse(precision == 10, first, next_start - 1)
  last <- as.Date(last, origin = "1970-01-01")
  last[!ok] <- NA

  list(ok = ok, first = first, last = last)
}

#' Convert `collection_date` values from a declared format to the standard one
#'
#' Rewrites dates written in the format a dataset declares as `yyyy-mm-dd`,
#' `yyyy-mm` or `yyyy`. A value is never guessed at: one that does not match
#' the declared format is returned unchanged, so `dataset_test()` reports it
#' rather than the build storing a guess. Values that are already standard pass
#' through untouched, and a range of years written with a hyphen, `2019-2020`,
#' becomes `2019/2020`.
#'
#' The build calls this on the `collection_date` column(s) of `data.csv` for a
#' dataset that sets `collection_date_format` or `collection_date_timezone` in
#' its `metadata.yml`, after `custom_R_code` has run. It can also be called from
#' `custom_R_code`, for a dataset that needs to convert dates before combining
#' them -- for example, to paste a start and an end column into a range.
#'
#' @param x Vector of dates as read from `data.csv`: character, numeric, `Date`
#'   or `POSIXct`
#' @param format Character vector of the formats the values are written in,
#'   tried in turn for each value: any of `"ymd"`, `"dmy"`, `"mdy"`, `"ym"`,
#'   `"my"` and `"y"`. The order sets the precision kept, so a column holding
#'   full dates, month-year values and bare years is declared
#'   `c("dmy", "my", "y")` -- or `dmy my y` in `metadata.yml`. Formats that
#'   could read the same value two ways -- `"dmy"` with `"mdy"`, say -- cannot
#'   be combined. `"ym"` needs a four-digit year, since `15-Mar` is how Excel
#'   writes the 15th of March with no year.
#'
#'   `"auto"` works the format out from the whole column: it tries
#'   `dmy my y`, `mdy my y` and `ymd ym y`, and uses the one that reads every
#'   value any of them can. If more than one does and they give different
#'   dates -- a column whose values could all be day-first or month-first, such
#'   as `4/07/2022` -- it converts nothing, so the curator declares which. It
#'   decides for the column, never value by value, so it cannot read one value
#'   day-first and the next month-first.
#'
#'   Within a value, day, month and year may be separated by `-`, `/`, `.`, `,`
#'   or spaces, or not at all (`20190206`). Months may be numbers or English
#'   names, full or abbreviated, and a leading weekday name is ignored
#'   (`Thr Nov 18 2010`, as LI-6400 files write it). A two-digit year is taken as the most recent
#'   year ending in those digits that is not in the future, so `08` is 2008 and
#'   `78` is 1978. A time of day following the date is dropped.
#' @param timezone Time zone to take the date in, for values that are a point in
#'   time -- a `POSIXct` column, or text ending in `Z` or a UTC offset -- as an
#'   Olson name such as `"Australia/Sydney"`. Without it those values are
#'   returned unchanged: `2022-06-03T14:00:00Z` is 3 June in UTC but 4 June in
#'   Sydney, and only the dataset's curator knows which is meant.
#'
#' @return Character vector the length of `x`
#' @export
#'
#' @examples
#' util_format_collection_date(c("2-Sep-08", "15/10/2008", "Oct 2008", "2008"), c("dmy", "my", "y"))
#' util_format_collection_date("2022-06-03T14:00:00Z", timezone = "Australia/Sydney")
util_format_collection_date <- function(x, format = NULL, timezone = NULL) {
  format <- util_check_collection_date_format(format)
  timezone <- util_check_collection_date_timezone(timezone)

  if (inherits(x, "POSIXt")) {
    if (is.null(timezone)) {
      return(ifelse(is.na(x), NA_character_, format(x, "%Y-%m-%d %H:%M:%S %Z")))
    }
    return(ifelse(is.na(x), NA_character_, format(x, "%Y-%m-%d", tz = timezone)))
  }

  if (inherits(x, "Date")) {
    return(ifelse(is.na(x), NA_character_, format(x, "%Y-%m-%d")))
  }

  if (is.numeric(x)) {
    x <- ifelse(is.na(x), NA_character_, format(x, scientific = FALSE, trim = TRUE))
  }

  x <- as.character(x)
  values <- unique(x[!is.na(x)])

  if (identical(format, "auto")) {
    format <- util_collection_date_auto(values)$format
  }

  converted <- vapply(
    values, util_format_collection_date_one, character(1),
    format = format, timezone = timezone, USE.NAMES = FALSE
  )
  converted[match(x, values)]
}

# The formats `auto` chooses between: a full date written day-first,
# month-first or year-first, each followed by the coarser precisions a column
# of such dates also holds
util_collection_date_families <- list(
  dmy = c("dmy", "my", "y"),
  mdy = c("mdy", "my", "y"),
  ymd = c("ymd", "ym", "y")
)

#' Work out the format of a column of dates, or decline to
#'
#' Reads every value in each of the formats in `util_collection_date_families`,
#' and chooses the one that reads all the values any of them can. If more than
#' one does, they must give the same dates -- as for a column of `Jan-96`
#' values, which `dmy my y` and `mdy my y` both read as `1996-01`. Otherwise
#' nothing is chosen, so a column whose values could all be day-first or
#' month-first (`4/07/2022`) is left for the curator to declare, as is one
#' mixing values only day-first can read with values only month-first can.
#' Values no format reads are left out, so one malformed value does not block
#' the rest.
#'
#' @param values Character vector of dates
#'
#' @return List with `format`, the chosen formats or `NULL`, and `fits`, the
#'   names of the formats that read every readable value
#' @noRd
util_collection_date_auto <- function(values) {
  values <- unique(values[!is.na(values)])

  readings <- lapply(util_collection_date_families, function(format) {
    out <- vapply(
      values, util_format_collection_date_one, character(1),
      format = format, timezone = NULL, USE.NAMES = FALSE
    )
    ifelse(util_collection_date_is_valid(out) %in% TRUE, out, NA_character_)
  })

  readable <- Reduce(`|`, lapply(readings, function(r) !is.na(r)))
  fits <- names(readings)[vapply(readings, function(r) !anyNA(r[readable]), logical(1))]
  agree <- length(fits) > 0 &&
    all(vapply(fits, function(f) identical(readings[[f]][readable], readings[[fits[1]]][readable]), logical(1)))

  list(
    format = if (agree) util_collection_date_families[[fits[1]]] else NULL,
    fits = fits,
    readings = readings,
    values = values
  )
}

#' Explain why `auto` could not choose a format, for `dataset_test()`
#'
#' @return A sentence, or `""` if `auto` can choose one for these values
#' @noRd
util_collection_date_auto_message <- function(values) {
  auto <- util_collection_date_auto(values)
  if (!is.null(auto$format)) {
    return("")
  }

  if (length(auto$fits) == 0) {
    return("`auto` found no one format that reads them all, so a column mixing formats needs `custom_R_code`.")
  }

  # A value the candidate formats read differently, to show why
  first <- auto$readings[[auto$fits[1]]]
  differs <- which(Reduce(`|`, lapply(auto$fits[-1], function(f) auto$readings[[f]] != first)) %in% TRUE)[1]
  sprintf(
    "`auto` cannot tell whether they are written %s: '%s' reads as %s. Declare the one they are written in.",
    paste0("`", auto$fits, "`", collapse = " or "),
    auto$values[differs],
    paste(vapply(auto$fits, function(f) auto$readings[[f]][differs], character(1)), collapse = " or ")
  )
}

#' @noRd
util_format_collection_date_one <- function(value, format, timezone) {
  value <- trimws(value)

  if (isTRUE(util_collection_date_is_valid(value))) {
    return(value)
  }

  # A point in time, which falls on different dates in different time zones
  if (grepl("[0-9]:[0-9]{2}(:[0-9]{2}(\\.[0-9]+)?)? ?(Z|[+-][0-9]{2}:?[0-9]{2})$", value)) {
    if (is.null(timezone)) {
      return(value)
    }
    instant <- lubridate::ymd_hms(value, quiet = TRUE)
    return(if (is.na(instant)) value else format(instant, "%Y-%m-%d", tz = timezone))
  }

  # A range of years written with a hyphen, `2019-2020`, can be read only one way
  if (grepl("^[0-9]{4} ?[-\u2013] ?[0-9]{4}$", value)) {
    years <- gsub(" ?[-\u2013] ?", "/", value)
    return(if (isTRUE(util_collection_date_is_valid(years))) years else value)
  }

  # A local time of day does not move the date, so it is dropped
  date <- sub("[ T][0-9]{1,2}:[0-9]{2}(:[0-9]{2}(\\.[0-9]+)?)?( ?[AaPp][Mm])?$", "", value)

  for (f in format) {
    converted <- util_collection_date_match(date, f)
    if (!is.na(converted) && isTRUE(util_collection_date_is_valid(converted))) {
      return(converted)
    }
  }

  value
}

#' Read one value as one declared format
#'
#' @return The value as `yyyy-mm-dd`, `yyyy-mm` or `yyyy`, to the precision
#' `format` gives, or `NA` if it does not have that shape. Whether the date
#' exists is left to the caller.
#' @noRd
util_collection_date_match <- function(value, format) {
  roles <- strsplit(format, "")[[1]]
  tokens <- strsplit(value, "[-/., ]+")[[1]]
  tokens <- tokens[tokens != ""]

  # A leading weekday adds nothing to the date. LI-6400 files write them, with
  # Thursday as `Thr`: `Thr Nov 18 2010`
  weekdays <- c(
    "monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday",
    "mon", "tue", "tues", "wed", "thu", "thur", "thurs", "thr", "fri", "sat", "sun"
  )
  if (length(tokens) > length(roles) && tolower(tokens[1]) %in% weekdays) {
    tokens <- tokens[-1]
  }

  # Written without separators: yyyymmdd, ddmmyyyy, mmddyyyy, yyyymm or mmyyyy
  if (length(tokens) == 1 && length(roles) > 1 && grepl("^[0-9]+$", tokens)) {
    widths <- list(ymd = c(4, 2, 2), dmy = c(2, 2, 4), mdy = c(2, 2, 4), ym = c(4, 2), my = c(2, 4))[[format]]
    if (nchar(tokens) != sum(widths)) {
      return(NA_character_)
    }
    tokens <- substring(tokens, cumsum(widths) - widths + 1, cumsum(widths))
  }

  if (length(tokens) != length(roles)) {
    return(NA_character_)
  }

  # A two-digit year before a month is how Excel writes day-month with no year
  # (`15-Mar`), not a year-month, so `ym` needs all four digits
  if (format == "ym" && !grepl("^[0-9]{4}$", tokens[1])) {
    return(NA_character_)
  }

  year <- util_collection_date_year(tokens[roles == "y"])
  month <- if ("m" %in% roles) util_collection_date_month(tokens[roles == "m"]) else NULL
  day <- NULL
  if ("d" %in% roles) {
    day <- if (grepl("^[0-9]{1,2}$", tokens[roles == "d"])) as.integer(tokens[roles == "d"]) else NA_integer_
  }

  if (is.na(year) || isTRUE(is.na(month)) || isTRUE(is.na(day))) {
    return(NA_character_)
  }

  paste0(
    sprintf("%04d", year),
    if (!is.null(month)) sprintf("-%02d", month),
    if (!is.null(day)) sprintf("-%02d", day)
  )
}

#' @noRd
util_collection_date_year <- function(token) {
  if (grepl("^[0-9]{4}$", token)) {
    return(as.integer(token))
  }
  if (grepl("^[0-9]{2}$", token)) {
    # The most recent year ending in these digits that is not in the future
    this_year <- as.integer(format(Sys.Date(), "%Y"))
    year <- this_year - (this_year - as.integer(token)) %% 100
    return(year)
  }
  NA_integer_
}

#' @noRd
util_collection_date_month <- function(token) {
  if (grepl("^[0-9]{1,2}$", token)) {
    month <- as.integer(token)
    return(if (month >= 1 && month <= 12) month else NA_integer_)
  }
  token <- tolower(token)
  month <- match(token, tolower(month.name))
  if (is.na(month)) month <- match(token, tolower(month.abb))
  if (is.na(month) && token == "sept") month <- 9L
  month
}

#' Validate a dataset's `collection_date_format`
#'
#' In `metadata.yml` several formats are written as one space-separated value,
#' `dmy my y`, the convention for multiple values elsewhere in traits.build.
#'
#' @return The formats as a character vector, empty when none is declared
#' @noRd
util_check_collection_date_format <- function(format) {
  format <- unlist(strsplit(as.character(unlist(format)), "\\s+"))
  format <- format[!is.na(format) & format != "" & format != ".na"]
  if (length(format) == 0) {
    return(character(0))
  }

  allowed <- c("ymd", "dmy", "mdy", "ym", "my", "y", "auto")
  unknown <- setdiff(format, allowed)
  if (length(unknown) > 0) {
    stop(
      sprintf(
        "`collection_date_format` must be one or more of %s, not '%s'",
        paste0("`", allowed, "`", collapse = ", "), paste(unknown, collapse = "', '")
      ),
      call. = FALSE
    )
  }

  if ("auto" %in% format && length(format) > 1) {
    stop("`collection_date_format: auto` works out the formats itself, so cannot be combined with others", call. = FALSE)
  }

  if (sum(format %in% c("ymd", "dmy", "mdy")) > 1 || sum(format %in% c("ym", "my")) > 1) {
    stop(
      sprintf(
        paste0(
          "`collection_date_format` combines formats that read the same value two ways ('%s'). ",
          "Convert a column that mixes them with `custom_R_code` instead."
        ),
        paste(format, collapse = "', '")
      ),
      call. = FALSE
    )
  }

  format
}

#' Validate a dataset's `collection_date_timezone`
#'
#' @return The time zone, or `NULL` when none is declared
#' @noRd
util_check_collection_date_timezone <- function(timezone) {
  timezone <- unlist(timezone)
  if (length(timezone) == 0 || (length(timezone) == 1 && (is.na(timezone) || timezone == ".na"))) {
    return(NULL)
  }
  if (length(timezone) != 1 || !timezone %in% OlsonNames()) {
    stop(
      sprintf(
        "`collection_date_timezone` must be one Olson time zone name, such as 'Australia/Sydney', not '%s'",
        paste(timezone, collapse = "', '")
      ),
      call. = FALSE
    )
  }
  timezone
}


#' Flatten the `source` block of a `metadata.yml` into one row per reference
#'
#' A dataset's `source:` block holds its `dataset` reference (the dataset
#' itself, keyed by its `dataset_id`) as a single entry, and its `source`
#' references (for a compilation, the studies observations were taken from, each
#' named in the data's `source_id`) and `secondary` references (later
#' publications re-using the same data) as lists:
#'
#' ```yaml
#' source:
#'   dataset:
#'     key: Smith_2020
#'     ...
#'   source:
#'   - key: Jones_1999
#'     ...
#'   - key: Brown_2005
#'     ...
#'   secondary:
#'   - key: Smith_2021
#'     ...
#' ```
#'
#' Either list may instead name a `.yml` file (holding the list) or a `.bib`
#' file kept beside `metadata.yml`, `source: sources.yml`; [read_metadata()]
#' reads it in place.
#'
#' Earlier versions of traits.build wrote the dataset's reference as `primary`,
#' original sources as `original_source` or `original`, and every reference as
#' its own named entry (`secondary_01`, `original_01`, ...). Those shapes are no
#' longer read: with `strict = TRUE` they are an error naming the entry, and
#' [metadata_convert_sources()] converts them. `dataset_test()` reads with
#' `strict = FALSE`, so that it can report the old shape as a failure and still
#' check everything else about the file.
#'
#' @param source The `source` element of a metadata list, as read by
#'   `read_metadata()`
#' @param strict Stop on an entry that is not in the expected shape (the
#'   default), or flatten it and flag it in the `legacy` column
#'
#' @return A tibble with one row per reference: `slot` (the entry's name in
#'   `metadata.yml`), `type` (`dataset`, `source` or `secondary`; an old name
#'   is given its current type), `key`, `legacy` (`TRUE` for an entry not in
#'   the expected shape: written in an old shape, or a bare value such as
#'   `secondary: Smith_2021` where a reference's fields belong) and `entry`, a
#'   list-column holding the reference's fields.
#' @export
#' @examples
#' source <- list(
#'   dataset = list(key = "Smith_2020", bibtype = "Article"),
#'   source = list(
#'     list(key = "Jones_1999", bibtype = "Thesis"),
#'     list(key = "Brown_2005", bibtype = "Book")
#'   )
#' )
#' util_flatten_sources(source)
util_flatten_sources <- function(source, strict = TRUE) {

  empty <- tibble::tibble(
    slot = character(), type = character(), key = character(),
    legacy = logical(), entry = list()
  )

  if (is.null(source) || !is.list(source) || length(source) == 0 || is.null(names(source))) {
    return(empty)
  }

  list_types <- c("source", "secondary")
  known_types <- c("dataset", list_types)

  rows <- lapply(names(source), function(slot) {

    x <- source[[slot]]
    # `secondary: .na`, or an empty entry: nothing to record
    if (length(x) == 0 || (!is.list(x) && all(is.na(x)))) return(NULL)

    is_entry <- is.list(x) && !is.null(names(x))   # one reference, as a mapping
    entries <- if (is_entry) list(x) else as.list(x)
    # A bare value where a reference belongs (`secondary: Smith_2021`, or a
    # list item that is not a mapping) is not a reference: flag it rather than
    # let it drop out unseen
    is_mapping <- vapply(entries, function(e) is.list(e) && !is.null(names(e)), logical(1))

    if (slot == "dataset") {
      type <- "dataset"
      legacy <- !is_entry
    } else if (slot %in% list_types) {
      type <- slot
      legacy <- is_entry | !is_mapping
    } else {
      # An old name: `primary`, `original_source`, `original`, a numbered entry
      # (`secondary_01`, `original_01`, ...), or an unknown name
      type <- util_source_type_current(slot)
      legacy <- type %in% known_types
    }

    tibble::tibble(
      slot = slot,
      type = type,
      key = vapply(entries, function(e) {
        if (!is.list(e) || is.null(e[["key"]])) NA_character_ else as.character(e[["key"]])
      }, character(1)),
      legacy = legacy,
      entry = entries
    )
  })

  out <- dplyr::bind_rows(c(list(empty), rows))

  if (strict) {
    bad <- unique(out$slot[out$legacy])
    if (length(bad) > 0) {
      stop(sprintf(
        paste0(
          "`source` in metadata.yml has entries in a shape traits.build no ",
          "longer reads: `%s`. `dataset` is a single reference; `source` and ",
          "`secondary` each hold a list of references, one `- key:` item per ",
          "reference (`primary` is now `dataset`, and `original_source` is now ",
          "`source`). `metadata_convert_sources()` converts the old shapes."),
        paste(bad, collapse = "`, `")), call. = FALSE)
    }
    unknown <- unique(out$slot[!out$type %in% known_types])
    if (length(unknown) > 0) {
      stop(sprintf(
        "`source` in metadata.yml: `%s` is not a type of reference; use `dataset`, `source` or `secondary`.",
        paste(unknown, collapse = "`, `")), call. = FALSE)
    }
  }

  out
}


#' The current name of a type of reference
#'
#' Maps the names `source:` entries were written under by earlier versions of
#' traits.build onto the current types: `primary` is `dataset`; `original`,
#' `original_source` and their numbered forms are `source`; `secondary_01` and
#' the like are `secondary`. Any other name is returned unchanged.
#'
#' @param slot Name of an entry in a `source:` block
#'
#' @return Character string
#' @noRd
util_source_type_current <- function(slot) {
  type <- stringr::str_remove(slot, "_[0-9]+$")
  dplyr::case_when(
    type == "primary" ~ "dataset",
    type %in% c("original", "original_source") ~ "source",
    TRUE ~ type
  )
}


#' Is this reference list a reference to a separate file?
#'
#' @param x A `source` or `secondary` element of a `source:` block
#'
#' @return `TRUE` for a single string naming a `.yml`, `.yaml` or `.bib` file
#' @noRd
util_sources_is_file <- function(x) {
  is.character(x) &&
    length(x) == 1 &&
    !is.na(x) &&
    grepl("\\.(ya?ml|bib)$", x, ignore.case = TRUE)
}


#' Read a list of references from a separate file
#'
#' A compilation can name dozens of studies its observations were taken from, and
#' holding them inline makes the `source:` block the bulk of `metadata.yml`.
#' Either list -- `source:` or `secondary:` -- can instead name a file kept
#' beside `metadata.yml`, `source: sources.yml`, as `locations:` can name a csv.
#'
#' A `.yml` file holds the list exactly as it would be written inline, one
#' `- key:` item per reference. A `.bib` file holds one BibTeX entry per
#' reference, its citation key becoming the reference's `key`.
#'
#' @param file Name of the file, relative to the metadata file
#' @param path Location of the metadata file
#'
#' @return A list of references, carrying the file it was read from as an
#'   attribute
#' @noRd
util_read_sources_file <- function(file, path) {

  full <- file.path(dirname(path), file)

  if (!file.exists(full)) {
    stop(
      sprintf(
        paste0(
          "%s names `%s` as a list of references, but %s does not exist.\n",
          "  A reference list naming a .yml or .bib file is read from that ",
          "file, which must sit beside `metadata.yml`."
        ),
        path, file, full
      ),
      call. = FALSE
    )
  }

  if (grepl("\\.bib$", file, ignore.case = TRUE)) {
    bib <- RefManageR::ReadBib(full, check = FALSE)
    refs <- lapply(seq_along(bib), function(i) {
      ref <- util_bib_to_list(bib[[i]])
      # `dateobj` is RefManageR's parse of the date, not a field of the entry
      ref[["dateobj"]] <- NULL
      # A title braced to keep its capitalisation, `{{A Title}}`, is read with
      # one pair left; the build adds that pair back itself
      if (!is.null(ref[["title"]])) {
        ref[["title"]] <- sub("^\\{(.*)\\}$", "\\1", ref[["title"]])
      }
      # Key and type first, as they are written inline
      ref[c("key", "bibtype", setdiff(names(ref), c("key", "bibtype")))]
    })
  } else {
    refs <- yaml::read_yaml(full)
    is_mapping <- vapply(refs, function(e) is.list(e) && !is.null(names(e)), logical(1))
    if (!is.list(refs) || !is.null(names(refs)) || !all(is_mapping)) {
      stop(
        sprintf(
          "%s must hold a list of references, one `- key:` item per reference.",
          full
        ),
        call. = FALSE
      )
    }
  }

  attr(refs, "sources_file") <- file
  refs
}


#' Read any reference lists a `source:` block names as separate files
#'
#' @param source The `source` element of a metadata list
#' @param path Location of the metadata file
#'
#' @return The `source` element, with each file named in place of a list read
#'   in
#' @noRd
util_read_sources_files <- function(source, path) {
  for (type in intersect(c("source", "secondary"), names(source))) {
    if (util_sources_is_file(source[[type]])) {
      source[[type]] <- util_read_sources_file(source[[type]], path)
    }
  }
  source
}


#' Write a reference list back to the file it was read from
#'
#' @param refs A list of references read by `util_read_sources_file()`
#' @param path Location of the metadata file
#'
#' @return The name of the file, to stand in for the list in `metadata.yml`
#' @noRd
util_write_sources_file <- function(refs, path) {

  file <- attr(refs, "sources_file")
  full <- file.path(dirname(path), file)
  refs <- unname(lapply(refs, function(e) e))

  if (grepl("\\.bib$", file, ignore.case = TRUE)) {
    bib <- refs %>% lapply(RefManageR::as.BibEntry) %>% purrr::reduce(c)
    RefManageR::WriteBib(bib, full, verbose = FALSE)
  } else {
    txt <- yaml::as.yaml(refs, column.major = FALSE, indent = 2) %>%
      gsub(": ~", ":", ., fixed = TRUE)
    con <- file(full, "w", encoding = "UTF-8")
    on.exit(close(con))
    cat(txt, file = con)
  }

  file
}
