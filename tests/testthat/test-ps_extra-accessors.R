test_that("ps_counts warns and errors as expected", {
  data("shao19")

  # throw warning or error on non-integer elements (below 1, not zero)
  shao19@otu_table[1:3, ] <- 0.2
  expect_silent(
    object = microViz:::ps_counts(shao19, warn = FALSE)
  )
  expect_warning(
    object = microViz:::ps_counts(shao19, warn = TRUE),
    regexp = "otu_table contains 4932 values that are not non-negative integers"
  )
  expect_error(
    object = microViz:::ps_counts(shao19, warn = "error"),
    regexp = "otu_table contains 4932 values that are not non-negative integers"
  )

  # throw warning or error on NAs
  shao19@otu_table[1:5, ] <- NA
  expect_silent(
    object = microViz:::ps_counts(shao19, warn = FALSE)
  )
  expect_warning(
    object = microViz:::ps_counts(shao19, warn = TRUE),
    regexp = "otu_table contains 8220 NAs"
  )
  expect_error(
    object = microViz:::ps_counts(shao19, warn = "error"),
    regexp = "otu_table contains 8220 NAs"
  )
})

test_that("sample data are returned without mangling names", {
  data("dietswap", package = "microbiome")
  phyloseq::sample_data(dietswap)[["b a d"]] <- 1:phyloseq::nsamples(dietswap)
  phyloseq::sample_names(dietswap) <- paste(
    phyloseq::sample_names(dietswap), 1:phyloseq::nsamples(dietswap)
  )
  df <- microViz:::samdatAsDataframe(dietswap)
  expect_s3_class(df, "data.frame")
  expect_equal(
    object = colnames(df),
    expected = phyloseq::sample_variables(dietswap)
  )
  expect_equal(
    object = rownames(df),
    expected = phyloseq::sample_names(dietswap)
  )
})

test_that("otu_get subsetting works as expected", {
  data("shao19")
  expect_identical(
    object = otu_get(shao19, samples = "B01042_mo", taxa = "Roseburia hominis"),
    expected = otu_get(shao19)["B01042_mo", "Roseburia hominis"]
  )
  expect_identical(
    object = otu_get(shao19, samples = "B01042_mo", taxa = NA),
    expected = otu_get(shao19)["B01042_mo", ]
  )
  expect_identical(
    object = otu_get(shao19, taxa = "Roseburia hominis"),
    expected = otu_get(shao19)[, "Roseburia hominis"]
  )
  expect_error(
    object = otu_get(shao19, taxa = c("Roseburia homini", "bugs")),
    regexp = "The following taxa were not found in the otu table:"
  )
  expect_error(
    object = otu_get(shao19, taxa = c("Roseburia homini", "bugs", NA, NA)),
    regexp = "Roseburia homini / bugs / NA"
  )
  expect_error(
    object = otu_get(shao19, samples = c("Roseburia hominis", "bugs")),
    regexp = "The following samples were not found in the otu table:"
  )
  expect_error(otu_get(shao19, samples = 1:5000), "Invalid sample selection")
  expect_error(otu_get(shao19, taxa = 1:50000), "Invalid taxa selection")
})

otu_counts <- matrix(
  1:12, nrow = 3, byrow = TRUE,
  dimnames = list(c("S1", "S2", "S3"), c("A", "B", "C", "D"))
)

test_that("otu_get returns samples as rows for either input orientation", {
  samples_as_rows <- phyloseq::otu_table(otu_counts, taxa_are_rows = FALSE)
  taxa_as_rows <- phyloseq::otu_table(t(otu_counts), taxa_are_rows = TRUE)

  expect_identical(otu_get(samples_as_rows), samples_as_rows)
  expect_identical(otu_get(taxa_as_rows), samples_as_rows)
})

test_that("otu_get preserves the requested sample and taxon order", {
  otu <- phyloseq::otu_table(t(otu_counts), taxa_are_rows = TRUE)
  result <- otu_get(otu, samples = c(3, 1), taxa = c(4, 2))

  expect_identical(as(result, "matrix"), otu_counts[c(3, 1), c(4, 2)])
})
