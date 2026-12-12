## The nine example datasets only ever use `taxonomic_resolution: species`, so
## until these tests existed thirteen of the fourteen ranks the real databases
## use were never exercised -- including the six invertebrate ranks in
## `ausinvertraits.build`, which the paper's claim of a workflow generalised
## beyond plants rests on. See #225.
##
## `dataset_update_taxonomy()` gives each taxon the row of the taxon list that
## holds its name in full, whatever its rank. It once worked out a shorter name
## to match on from a list of botanical ranks, but that name had been dropped
## unused since #111, so the list was removed (#225) and these tests pin what
## the function has done all along.

# Ranks used across austraits.build, ausinvertraits.build and AusFizz
botanical_ranks <- c("species", "subspecies", "variety", "form", "series",
                     "genus", "family", "order", "class")

invertebrate_ranks <- c("subfamily", "suborder", "subgenus", "superfamily",
                        "supertribe", "tribe")

# A taxon list with one taxon at each rank, all sharing the first word of their
# name, and a processed dataset with a measurement for each of them
taxon_list_at <- function(ranks) {
  tibble::tibble(
    aligned_name = sprintf("Aphaenogaster sp. [%s; Smith_2020]", ranks),
    taxon_name = .data$aligned_name,
    taxon_rank = ranks,
    taxonomic_status = "accepted",
    family = paste("family of the taxon at rank", ranks)
  )
}

database_raw_with <- function(taxon_names, taxonomic_resolution = NA_character_) {
  traits <- tibble::tibble(
    dataset_id = "Test", source_id = NA_character_, taxon_name = taxon_names,
    taxonomic_resolution = taxonomic_resolution, trait_name = "leaf_area", value = "1"
  )
  list(
    traits = traits,
    excluded_data = traits[0, ],
    taxonomic_updates = tibble::tibble(
      dataset_id = "Test", original_name = taxon_names, aligned_name = taxon_names,
      taxonomic_resolution = taxonomic_resolution
    )
  )
}


test_that("a taxon at any rank gets its own row of the taxon list", {
  all_ranks <- c(botanical_ranks, invertebrate_ranks)
  taxa <- taxon_list_at(all_ranks)

  updated <- dataset_update_taxonomy(database_raw_with(taxa$aligned_name), taxa)

  # One taxon per rank, none collapsed onto the genus they share
  expect_equal(nrow(updated$taxa), length(all_ranks))
  expect_setequal(updated$taxa$taxon_name, taxa$taxon_name)
  expect_equal(
    updated$taxa$family,
    taxa$family[match(updated$taxa$taxon_name, taxa$taxon_name)]
  )
  expect_equal(
    updated$taxa$taxon_rank,
    taxa$taxon_rank[match(updated$taxa$taxon_name, taxa$taxon_name)]
  )
})


test_that("the rank recorded for a name does not change which row it gets", {
  # `taxonomic_resolution` is not validated against any vocabulary, so a typo
  # or a missing value reaches this function, as does a coarse rank recorded
  # against a binomial. None of them changes the match
  taxa <- tibble::tibble(
    aligned_name = c("Acacia", "Acacia dealbata"),
    taxon_name = .data$aligned_name,
    taxon_rank = c("genus", "species"),
    family = c("family of the genus row", "family of the species row")
  )

  for (resolution in c("species", "genus", "tribe", "speceis", NA_character_)) {
    updated <- dataset_update_taxonomy(database_raw_with("Acacia dealbata", resolution), taxa)

    expect_equal(updated$taxa$taxon_name, "Acacia dealbata", info = resolution)
    expect_equal(updated$taxa$taxon_rank, "species", info = resolution)
    expect_equal(updated$taxa$family, "family of the species row", info = resolution)
  }
})


test_that("a bracketed qualifier is part of the name that is matched", {
  # Manuscript names such as `Acacia sp. [Kimberley Flora]` are held in the
  # taxon list with their qualifier, and are not matched as `Acacia sp.` or as
  # `Acacia`
  taxa <- tibble::tibble(
    aligned_name = c("Acacia", "Acacia sp. [Kimberley Flora]"),
    taxon_name = .data$aligned_name,
    taxon_rank = c("genus", "genus"),
    family = c("family of the genus row", "family of the bracketed row")
  )

  updated <- dataset_update_taxonomy(database_raw_with("Acacia sp. [Kimberley Flora]"), taxa)

  expect_equal(updated$taxa$taxon_name, "Acacia sp. [Kimberley Flora]")
  expect_equal(updated$taxa$family, "family of the bracketed row")
})


test_that("a name absent from the taxon list is kept, with nothing merged in", {
  taxa <- taxon_list_at("species")

  updated <- dataset_update_taxonomy(database_raw_with("Acacia dealbata"), taxa)

  expect_equal(updated$traits$taxon_name, "Acacia dealbata")
  expect_equal(updated$taxa$taxon_name, "Acacia dealbata")
  expect_true(is.na(updated$taxa$taxon_rank))
})


test_that("`taxonomic_resolution` is dropped from the traits and excluded data", {
  taxa <- taxon_list_at("species")
  updated <- dataset_update_taxonomy(database_raw_with(taxa$aligned_name, "species"), taxa)

  expect_false("taxonomic_resolution" %in% names(updated$traits))
  expect_false("taxonomic_resolution" %in% names(updated$excluded_data))
})
