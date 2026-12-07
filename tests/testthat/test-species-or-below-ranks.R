## `species_or_below_ranks` in the `metadata` block of `config/metadata.yml`
## names the ranks `dataset_new_taxa_trait_combinations()`, and so the dataset
## report, counts as a species or a taxon within one. The default is held in the
## schema and is the list the function had hardcoded (#225).
##
## `Test_2023_3` holds accepted taxa at three ranks: species, subspecies and
## variety.

resource_metadata <- get_schema("config/metadata.yml", "metadata")

with_ranks <- function(ranks) {
  m <- resource_metadata
  m[["species_or_below_ranks"]] <- ranks
  m
}

build_example <- function(metadata = resource_metadata) {
  suppressMessages(dataset_build(
    "examples/Test_2023_3/metadata.yml", "examples/Test_2023_3/data.csv",
    get_schema("config/traits.yml", "traits"), get_unit_conversions("config/unit_conversions.csv"),
    get_schema(), metadata, read_csv_char("config/taxon_list.csv")
  ))
}

# Taxon by trait combinations in the example, for accepted taxa at `ranks`
combinations_at <- function(database, ranks) {
  database$traits %>%
    dplyr::distinct(.data$taxon_name, .data$trait_name) %>%
    dplyr::left_join(database$taxa, by = "taxon_name") %>%
    dplyr::filter(.data$taxonomic_status == "accepted", .data$taxon_rank %in% ranks) %>%
    dplyr::count(.data$trait_name, name = "new_taxa")
}

counted <- function(database) {
  dataset_new_taxa_trait_combinations(database, "Test_2023_3") %>%
    dplyr::select(dplyr::all_of(c("trait_name", "new_taxa"))) %>%
    dplyr::arrange(.data$trait_name)
}


test_that("the default is the schema's list, which is the list once hardcoded", {
  default <- c("species", "subspecies", "variety", "form")

  expect_equal(util_species_or_below_ranks(), default)
  expect_equal(util_species_or_below_ranks(list()), default)
  expect_equal(util_species_or_below_ranks(resource_metadata), default)
  expect_equal(util_species_or_below_ranks(with_ranks(NA)), default)

  documented <- get_schema()[["database"]][["elements"]][["metadata"]][["elements"]]
  expect_equal(documented[["species_or_below_ranks"]][["default"]], default)
})


test_that("a database's own list replaces the default", {
  expect_equal(util_species_or_below_ranks(with_ranks(c("species", "subspecies"))), c("species", "subspecies"))
  expect_equal(util_species_or_below_ranks(with_ranks("species")), "species")
  # As a list of strings, with stray spaces and a repeat
  expect_equal(
    util_species_or_below_ranks(with_ranks(list("species", " subspecies ", "species"))),
    c("species", "subspecies")
  )
})


test_that("a setting that is not a list of ranks is refused", {
  refused <- "`species_or_below_ranks` in the `metadata` block of `config/metadata.yml` must be a list of one or more ranks"

  expect_error(util_species_or_below_ranks(with_ranks(character())), refused, fixed = TRUE)
  expect_error(util_species_or_below_ranks(with_ranks(list())), refused, fixed = TRUE)
  expect_error(util_species_or_below_ranks(with_ranks("")), refused, fixed = TRUE)
  expect_error(util_species_or_below_ranks(with_ranks(c("species", NA))), refused, fixed = TRUE)
  expect_error(util_species_or_below_ranks(with_ranks(1:2)), refused, fixed = TRUE)
  expect_error(util_species_or_below_ranks(with_ranks(TRUE)), refused, fixed = TRUE)
  expect_error(util_species_or_below_ranks(with_ranks(list(ranks = "species"))), refused, fixed = TRUE)
  expect_error(util_species_or_below_ranks(with_ranks(list(c("species", "subspecies")))), refused, fixed = TRUE)
})


test_that("leaving the setting out counts taxa at the default ranks", {
  # The examples' config sets nothing, so this is also what the dataset reports show
  expect_null(resource_metadata[["species_or_below_ranks"]])

  database <- build_example()
  expect_null(database$metadata[["species_or_below_ranks"]])

  # The example has taxa at more than one of the default ranks, so the ranks matter
  expect_gt(nrow(combinations_at(database, c("subspecies", "variety"))), 0)
  expect_equal(counted(database), combinations_at(database, c("species", "subspecies", "variety", "form")))
})


test_that("the setting is recorded in the database and decides which taxa are counted", {
  database <- build_example(with_ranks(c("subspecies", "variety")))

  expect_equal(database$metadata[["species_or_below_ranks"]], c("subspecies", "variety"))
  expect_equal(counted(database), combinations_at(database, c("subspecies", "variety")))
  expect_lt(sum(counted(database)$new_taxa), sum(counted(build_example())$new_taxa))

  # A rank no taxon has leaves nothing to count
  none <- build_example(with_ranks("cultivar"))
  expect_equal(nrow(dataset_new_taxa_trait_combinations(none, "Test_2023_3")), 0)
})


test_that("the setting also decides which taxa are counted from taxonomic resources", {
  # `resources$APC` names its taxa in `canonical_name`. Here it holds the
  # example's own taxa, so the counts are those read from `database$taxa`
  resources_for <- function(database) {
    list(APC = database$taxa %>% dplyr::rename(dplyr::all_of(c(canonical_name = "taxon_name"))))
  }
  from_resources <- function(database) {
    dataset_new_taxa_trait_combinations(database, "Test_2023_3", resources = resources_for(database)) %>%
      dplyr::select(dplyr::all_of(c("trait_name", "new_taxa"))) %>%
      dplyr::arrange(.data$trait_name)
  }

  default <- build_example()
  expect_equal(from_resources(default), counted(default))

  set <- build_example(with_ranks(c("subspecies", "variety")))
  expect_equal(from_resources(set), combinations_at(set, c("subspecies", "variety")))
})


test_that("the setting changes nothing else in the built database", {
  default <- build_example()
  set <- build_example(with_ranks(c("species", "subspecies")))

  set$metadata[["species_or_below_ranks"]] <- NULL
  expect_equal(set, default)
})


test_that("a setting that is not a list of ranks stops the count, naming the setting", {
  database <- build_example()
  database$metadata[["species_or_below_ranks"]] <- list(ranks = "species")

  expect_error(
    dataset_new_taxa_trait_combinations(database, "Test_2023_3"),
    "`species_or_below_ranks` in the `metadata` block",
    fixed = TRUE
  )
})
