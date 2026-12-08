# `process_generate_id_by_group()` replaced a grouped `mutate()` that called
# `process_generate_id()` once per group. It must give exactly what that did.
reference_ids <- function(x, g1, g2, prefix) {
  tibble::tibble(x = x, g1 = g1, g2 = g2) %>%
    dplyr::group_by(.data$g1, .data$g2) %>%
    dplyr::mutate(id = process_generate_id(.data$x, prefix)) %>%
    dplyr::pull(.data$id)
}

test_that("ids match process_generate_id() applied within each group", {
  set.seed(1)
  for (n in c(1, 5, 50, 2000)) {
    for (k in c(1, 3, 40)) {
      g1 <- sample(c(letters[1:k], NA), n, replace = TRUE)
      g2 <- sample(c("p1", "p2", NA), n, replace = TRUE)
      # Groups of up to ~1000 distinct values, to cross the padding widths
      x <- sample(c(sprintf("ind_%d", seq_len(max(1, n / 2))), NA), n, replace = TRUE)
      groups <- data.frame(g1 = g1, g2 = g2)
      expect_identical(process_generate_id_by_group(x, groups), reference_ids(x, g1, g2, ""))
      expect_identical(process_generate_id_by_group(x, groups, "entity_unk"), reference_ids(x, g1, g2, "entity_unk"))
      xn <- suppressWarnings(as.numeric(sub("ind_", "", x)))
      expect_identical(process_generate_id_by_group(xn, groups), reference_ids(xn, g1, g2, ""))
    }
  }
})

test_that("a group of 100 or 1000 values is padded as process_generate_id() pads it", {
  for (n in c(9, 10, 11, 99, 100, 101, 999, 1000, 1001)) {
    x <- sprintf("v%d", rev(seq_len(n)))
    expect_identical(
      process_generate_id_by_group(x, data.frame(g = rep("a", n))),
      process_generate_id(x, "")
    )
  }
})

test_that("all-NA and empty input give NA and nothing", {
  expect_identical(process_generate_id_by_group(c(NA, NA), data.frame(g = 1:2)), c(NA_character_, NA_character_))
  expect_identical(process_generate_id_by_group(character(0), data.frame(g = integer(0))), character(0))
})
