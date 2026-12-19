library(phyloseq)

# Taxon C occurs only in samples without a matching visit.
counts <- rbind(
  S1 = c(A = 1, B = 2, C = 0),
  S2 = c(A = 3, B = 4, C = 5),
  S3 = c(A = 6, B = 7, C = 0),
  S4 = c(A = 8, B = 9, C = 10)
)
samples <- data.frame(age = 21:24, row.names = rownames(counts))
ps <- phyloseq(otu_table(counts, taxa_are_rows = FALSE), sample_data(samples))
# Reverse the matches so joining by position would assign the wrong visits.
visits <- data.frame(id = c("S3", "S1"), visit = c(30, 10))

test_that("left joins match visits by sample name and fill gaps with NA", {
  result <- ps_join(ps, visits, match_sample_names = "id", type = "left")

  expected <- data.frame(id = rownames(samples), samples, visit = c(10, NA, 30, NA))
  expect_identical(as(sample_data(result), "data.frame"), expected)
  expect_identical(as(otu_table(result), "matrix"), counts)
})

test_that("inner joins keep matched samples and drop taxa absent from them", {
  result <- ps_join(ps, visits, match_sample_names = "id", type = "inner")

  matched <- c("S1", "S3")
  expected <- data.frame(
    id = matched, samples[matched, , drop = FALSE], visit = c(10, 30)
  )
  expect_identical(as(sample_data(result), "data.frame"), expected)
  expect_identical(as(otu_table(result), "matrix"), counts[matched, c("A", "B")])
})

test_that("semi and anti joins keep complementary samples without adding visits", {
  semi <- ps_join(
    ps, visits, match_sample_names = "id", type = "semi", keep_sample_name_col = FALSE
  )
  anti <- ps_join(
    ps, visits, match_sample_names = "id", type = "anti", keep_sample_name_col = FALSE
  )

  matched <- c("S1", "S3")
  unmatched <- c("S2", "S4")
  expect_identical(
    as(sample_data(semi), "data.frame"), samples[matched, , drop = FALSE]
  )
  expect_identical(
    as(sample_data(anti), "data.frame"), samples[unmatched, , drop = FALSE]
  )
  expect_identical(as(otu_table(semi), "matrix"), counts[matched, c("A", "B")])
  expect_identical(as(otu_table(anti), "matrix"), counts[unmatched, ])
})

# Integration checks on enterotype ----
data("enterotype", package = "phyloseq")

x <- enterotype
y <- data.frame(
  ID_var = sample_names(enterotype)[c(1:50, 101:150)],
  SeqTech = sample_data(enterotype)[c(1:50, 101:150), "SeqTech"],
  arbitrary_info = rep(c("A", "B"), 50)
)

for (j in c("full", "inner", "left", "anti", "semi")) {
  test_that(paste(j, "join stays the same"), {
    expect_snapshot(
      ps_join(x = x, y = y, match_sample_names = "ID_var", type = j)
    )
  })
}

test_that("right join equivalent to left join", {
  lefty <-
    ps_join(x = x, y = y, by = c("Sample_ID" = "ID_var", "SeqTech"), type = "left") %>%
    ps_select(-Sample_ID)

  righty <-
    ps_join(y = x, x = y, by = c("ID_var" = "Sample_ID", "SeqTech"), type = "right") %>%
    ps_select(dplyr::all_of(sample_variables(lefty)))

  expect_equal(lefty, righty)
})
