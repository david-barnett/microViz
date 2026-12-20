library(dplyr)

test_that("observed richness honours varname with a nonzero detection threshold", {
  ps <- microViz::ibd
  result <- ps_calc_richness(ps, "unique", detection = 1, varname = "richness_1")

  metadata <- phyloseq::sample_data(result)
  expected <- rowSums(otu_get(ps) > 1)
  expect_equal(metadata[["richness_1"]], unname(expected[rownames(metadata)]))
})

test_that("ps_calc_richness rejects multiple detection thresholds", {
  expect_error(
    ps_calc_richness(microViz::ibd, "unique", detection = c(0, 1)),
    "`detection` must be a single numeric threshold"
  )
})

test_that("microbiome chao1 results don't change", {

  # see https://github.com/microbiome/microbiome/issues/150
  # change seems to occur between bioconductor 3.13 and 3.14
  ps <-
    microViz::ibd %>%
    ps_filter(abx == "abx") %>%
    tax_fix() %>%
    tax_agg("Family") %>%
    ps_get()

  testthat::expect_snapshot_output(microbiome::richness(ps, "chao1"))
})


test_that("ps_calc_richness results don't change", {

  ps <-
    microViz::ibd %>%
    ps_filter(abx == "abx") %>%
    tax_fix() %>%
    ps_calc_richness("Genus", index = "observed") %>%
    ps_calc_richness("Family", index = "chao1")

  testthat::expect_snapshot_output(
    phyloseq::sample_data(ps)[, c("observed_Genus", "chao1_Family")]
  )
})

#
test_that("ps_calc_richness supported plot doesn't change", {
  p <- microViz::ibd %>%
    ps_filter(abx == "abx") %>%
    tax_fix() %>%
    ps_calc_richness("Genus", index = "observed") %>%
    ps_calc_richness("Family", index = "chao1") %>%
    tax_transform(rank = "Genus", trans = "comp_clr") %>% # now a legacy method
    ord_calc("PCA") %>%
    ord_plot(
      size = "observed_Genus", colour = "chao1_Family"
    ) +
    ggplot2::scale_radius(range = c(1, 6)) +
    ggplot2::scale_colour_viridis_c() +
    # explicit guide order: default order = 0 makes ggplot2 sort legends by a
    # hash of the guide params, which is not stable across R/rlang versions
    ggplot2::guides(
      size = ggplot2::guide_legend(order = 1),
      colour = ggplot2::guide_colorbar(order = 2)
    ) +
    ggplot2::theme_test()

  vdiffr::expect_doppelganger(title = "richness-pca", fig = p)
})

test_that("ps_calc_richness errors work", {
  psTest <- microViz::ibd %>%
    ps_filter(abx == "abx") %>%
    tax_filter(min_prevalence = 10) %>% # just for quick test purposes
    tax_fix()

  expect_error(
    object = psTest %>% ps_calc_richness(rank = "banana"),
    regexp = "`rank` must be the name of a valid rank:
Kingdom / Phylum / Class / Order / Family / Genus / Species
or: unique"
  )

  expect_error(
    object = psTest %>% ps_calc_richness(rank = "Genus", index = "lol"),
    regexp = 'must be one of "observed" or "chao1"'
  )

  expect_warning(
    object = psTest %>%
      ps_calc_richness(rank = "Genus") %>%
      ps_calc_richness(rank = "Genus"),
    regexp = "observed_Genus is already a variable in phyloseq sample data -> OVERWRITING"
  )
})
