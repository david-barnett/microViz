
library(ggplot2)
data("dietswap", package = "microbiome")

# create a couple of numerical variables to use as constraints or conditions
ps <- dietswap %>%
  ps_mutate(
    weight = dplyr::recode(bmi_group, obese = 3, overweight = 2, lean = 1),
    female = dplyr::if_else(sex == "female", true = 1, false = 0)
  ) %>%
  tax_filter(min_prevalence = 1)

# checkValidEllipsesOrdPlot ------

test_that("checkValidEllipsesOrdPlot works", {
  expect_error(
    microViz:::checkValidEllipsesOrdPlot(size = "1", ps = microViz::ibd),
    regexp = "1 is not a variable in the sample metadata"
  )
  expect_error(
    microViz:::checkValidEllipsesOrdPlot(fill = "#FF", ps = microViz::ibd),
    regexp = "#FF is not a variable in the sample metadata"
  )
  expect_error(
    microViz:::checkValidEllipsesOrdPlot(fill = "#ABG", ps = microViz::ibd),
    regexp = "#ABG is not a variable in the sample metadata"
  )
  expect_error(
    microViz:::checkValidEllipsesOrdPlot(colour = "#ABG", ps = microViz::ibd),
    regexp = "#ABG is not a variable in the sample metadata"
  )
  expect_no_error(
    microViz:::checkValidEllipsesOrdPlot(colour = "#Aa1", ps = microViz::ibd)
  )
  expect_no_error(
    microViz:::checkValidEllipsesOrdPlot("#1D2A3fff", ps = microViz::ibd)
  )
  expect_no_error(
    microViz:::checkValidEllipsesOrdPlot(colour = "pink", ps = microViz::ibd)
  )
  expect_no_error(
    microViz:::checkValidEllipsesOrdPlot(shape = "circle", ps = microViz::ibd)
  )
  expect_no_error(
    microViz:::checkValidEllipsesOrdPlot(shape = "abx", ps = microViz::ibd)
  )
  expect_no_error(
    microViz:::checkValidEllipsesOrdPlot(size = 4, ps = microViz::ibd)
  )
})

test_that("ord_plot reports unavailable axes for a one-dimensional PCA", {
  # With two phyla, CLR leaves only one independent dimension (#206).
  ord <- microViz::ibd %>%
    tax_select(c("Firmicutes", "Bacteroidetes")) %>%
    tax_transform("clr", rank = "Phylum") %>%
    ord_calc("PCA")

  expect_error(ord_plot(ord), "Requested axes 1 and 2, but only 1 axis is available")
})

test_that("ord_plot can reverse NMDS axes but rejects a missing third axis", {
  withr::local_seed(206)
  distances <- ps %>%
    ps_filter(dplyr::row_number() <= 25) %>%
    dist_calc("bray")
  # phyloseq prints the NMDS optimisation trace for precomputed distances.
  invisible(capture.output(ord <- ord_calc(distances, "NMDS")))

  site_scores <- vegan::scores(ord_get(ord), display = "sites")
  points <- ggplot2::layer_data(ord_plot(ord, axes = c(2, 1)))
  expect_equal(points$x, unname(site_scores[, 2]))
  expect_equal(points$y, unname(site_scores[, 1]))

  # vegan silently omits axis 3. ord_plot should fail before ggplot renders.
  expect_error(ord_plot(ord, axes = c(2, 3)), "Requested axes 2 and 3, but only 2 axes")
})

test_that("ord_plot can skip DCA axis 2 but rejects a missing fifth axis", {
  ord <- ps %>% tax_agg("unique") %>% ord_calc("DCA", verbose = FALSE)

  site_scores <- vegan::scores(ord_get(ord), display = "sites")
  points <- ggplot2::layer_data(ord_plot(ord, axes = c(1, 3)))
  expect_equal(points$x, unname(site_scores[, 1]))
  expect_equal(points$y, unname(site_scores[, 3]))

  # Report the four available axes instead of a subscript error from vegan.
  expect_error(ord_plot(ord, axes = c(4, 5)), "Requested axes 4 and 5, but only 4 axes")
})

# RDA ------------------------

p <- suppressMessages(
  # messages about scaling
  ps %>%
    # comp_clr is legacy method
    tax_transform("comp_clr", rank = "Genus") %>%
    ord_calc(constraints = c("weight", "female")) %>%
    ord_plot(colour = "bmi_group", plot_taxa = 1:3) +
    lims(x = c(-5, 6), y = c(-5, 5))
)


test_that("constrained rda plot gives correct positions", {
  vdiffr::expect_doppelganger("rda_triplot", fig = p)
  expect_snapshot(cat(p$data[1:50, 1, drop = TRUE]))
  expect_snapshot(cat(p$data[1:50, 2, drop = TRUE]))
  expect_snapshot(cat(p$layers[[2]]$data[, 1, drop = TRUE]))
  expect_snapshot(cat(p$layers[[3]]$data[, 1, drop = TRUE]))
  expect_snapshot(cat(p$layers[[3]]$data[, 2, drop = TRUE]))
})

# PCoA ------------------------

p2 <- suppressMessages(
  # messages about scaling
  ps %>%
    tax_transform("identity", rank = "Genus") %>%
    dist_calc("bray") %>%
    ord_calc(conditions = "weight", constraints = "female") %>%
    ord_plot(colour = "bmi_group", plot_taxa = TRUE)
)

test_that("partialed bray CAP plot gives correct positions", {
  expect_snapshot(cat(p2$data[1:50, 1, drop = TRUE]))
  expect_snapshot(cat(p2$data[1:50, 2, drop = TRUE]))
  expect_snapshot(cat(p2$layers[[2]]$data[, 1, drop = TRUE]))
})

# legacy method aitchison and clr PCA equivalence ----------------------------

p3 <- ps %>%
  tax_transform(trans = "comp_clr", rank = "Genus") %>%
  dist_calc("euclidean") %>%
  ord_calc(method = "PCoA") %>%
  ord_plot(colour = "bmi_group")

p4 <- ps %>%
  tax_transform(trans = "comp_clr", rank = "Genus") %>%
  ord_calc(method = "PCA") %>%
  ord_plot(colour = "bmi_group")

test_that("clr PCA equivalent to aitchison PCoA", {
  expect_equal(
    object = abs(round(unname(p3$data[, 1:2]), digits = 10)),
    expected = abs(round(unname(p4$data[, 1:2]), digits = 10))
  )
})

test_that("aitchison plot hasn't changed", {
  expect_snapshot(cat(abs(p3$data[1:50, 1, drop = TRUE])))
  expect_snapshot(cat(abs(p3$data[1:50, 2, drop = TRUE])))
  expect_snapshot(p3$layers)
})

test_that("clr PCA plot hasn't changed", {
  expect_snapshot(cat(p4$data[1:50, 1, drop = TRUE]))
  expect_snapshot(cat(p4$data[1:50, 2, drop = TRUE]))
  expect_snapshot(p4$layers)
})

# new default method aitchison and clr PCA equivalence -----------------------

p5 <- ps %>%
  tax_transform(trans = "identity", rank = "Genus") %>%
  dist_calc("aitchison") %>%
  ord_calc(method = "PCoA") %>%
  ord_plot(colour = "bmi_group")

p6 <- ps %>%
  tax_transform(trans = "clr", rank = "Genus") %>%
  ord_calc(method = "PCA") %>%
  ord_plot(colour = "bmi_group")

test_that("default clr PCA equivalent to aitchison PCoA", {
  expect_equal(
    object = abs(round(unname(p5$data[, 1:2]), digits = 10)),
    expected = abs(round(unname(p6$data[, 1:2]), digits = 10))
  )
})

test_that("default aitchison plot hasn't changed", {
  skip_if(
    packageVersion("microbiome") < "1.32.0",
    message = "requires microbiome >= 1.32.0 for current clr behaviour"
  )
  expect_snapshot(cat(abs(p5$data[1:50, 1, drop = TRUE])))
  expect_snapshot(cat(abs(p5$data[1:50, 2, drop = TRUE])))
  expect_snapshot(p5$layers)
})

test_that("default clr PCA plot hasn't changed", {
  skip_if(
    packageVersion("microbiome") < "1.32.0",
    message = "requires microbiome >= 1.32.0 for current clr behaviour"
  )
  expect_snapshot(cat(p6$data[1:50, 1, drop = TRUE]))
  expect_snapshot(cat(p6$data[1:50, 2, drop = TRUE]))
  expect_snapshot(p6$layers)
})

# ordExplainedVar ------

test_that("ordExplainedVar uses sumev attribute when present", {
  x <- c(PC1 = 4, PC2 = 2, PC3 = 1)
  expect_equal(microViz:::ordExplainedVar(x, 1:2), x[1:2] / 7)
  attr(x, "sumev") <- 10
  expect_equal(microViz:::ordExplainedVar(x, 1:2), x[1:2] / 10)
  attr(x, "sumev") <- NA
  expect_equal(microViz:::ordExplainedVar(x, 1:2), x[1:2] / 7)
})

test_that("ordExplainedVar matches vegan proportions explained", {
  pca <- ps %>%
    tax_transform("clr", rank = "Genus") %>%
    ord_calc(method = "PCA") %>%
    ord_get()
  expect_equal(
    unname(microViz:::ordExplainedVar(vegan::eigenvals(pca), 1:2)),
    unname(summary(vegan::eigenvals(pca))["Proportion Explained", 1:2])
  )
  data("varespec", package = "vegan")
  dca <- vegan::decorana(varespec)
  expect_equal(
    unname(microViz:::ordExplainedVar(vegan::eigenvals(dca), 1:2)),
    unname(summary(vegan::eigenvals(dca))["Proportion Explained", 1:2])
  )
})
