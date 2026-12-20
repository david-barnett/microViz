library(ggplot2)

# Sample names give the leading family and its percentage of reads.
# Greater sequencing depth in alpha_95 gives Alpha the most reads overall.
counts <- rbind(
  alpha_95 = c(95, 1, 2, 2),
  beta_50  = c(4, 3, 2, 1),
  beta_45  = c(8, 5, 4, 3),
  beta_70  = c(2, 4, 3, 1),
  alpha_45 = c(9, 5, 3, 3),
  gamma_45 = c(3, 5, 3, 9)
)
taxonomy <- cbind(
  Family = c("Alpha", "Beta", "Beta", "Gamma"),
  Genus = c("A1", "B1", "B2", "G1")
)
colnames(counts) <- rownames(taxonomy) <- taxonomy[, "Genus"]
samples <- data.frame(id = rownames(counts), row.names = rownames(counts))
example_ps <- phyloseq::phyloseq(
  phyloseq::otu_table(counts, taxa_are_rows = FALSE),
  phyloseq::tax_table(taxonomy),
  phyloseq::sample_data(samples)
)

test_that("dominance includes families that reach the threshold after aggregation", {
  result <- ps_calc_dominant(example_ps, rank = "Family", threshold = 0.5)

  # Beta reaches 5/10 at the cutoff but only 9/20 in the sample below it.
  metadata <- phyloseq::sample_data(result)
  expect_identical(
    setNames(metadata$dominant_Family, rownames(metadata)),
    c(
      alpha_95 = "Alpha", beta_50 = "Beta", beta_45 = "none",
      beta_70 = "Beta", alpha_45 = "none", gamma_45 = "none"
    )
  )
})

test_that("n_max excludes 'none' and keeps the most frequently dominant family", {
  result <- ps_calc_dominant(example_ps, rank = "Family", threshold = 0.5, n_max = 1)

  metadata <- phyloseq::sample_data(result)
  expect_identical(
    setNames(metadata$dominant_Family, rownames(metadata)),
    c(
      alpha_95 = "other", beta_50 = "Beta", beta_45 = "none",
      beta_70 = "Beta", alpha_45 = "none", gamma_45 = "none"
    )
  )
})

ps <- microViz::ibd %>%
  tax_filter(min_prevalence = 3) %>%
  tax_fix() %>%
  phyloseq_validate()

test_that("ps_calc_dominant supported plot doesn't change", {
  p <- ps %>%
    ps_calc_dominant(
      rank = "Family", other = "Other", none = "Not dominated",
      threshold = 0.4, n_max = 3
    ) %>%
    tax_transform(rank = "Genus", trans = "comp_clr") %>%
    ord_calc("PCA") %>%
    ord_plot(colour = "dominant_Family", size = 3, alpha = 0.6) +
    scale_colour_manual(values = c(
      Bacteroidaceae = "forestgreen", Lachnospiraceae = "darkblue",
      Ruminococcaceae = "darkorange", Other = "red", "Not dominated" = "grey"
    )) +
    theme_test()

  vdiffr::expect_doppelganger(title = "dominant-taxa-pca", fig = p)
})
