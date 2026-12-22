# Visualising compositions

``` r

options(width = 100)
library(microViz)
library(phyloseq)
library(ggplot2)
library(patchwork) # for arranging groups of plots
knitr::opts_chunk$set(fig.height = 6, fig.width = 9)
```

``` r

# Filter rare taxa, repair taxonomic labels and validate the IBD data
pseq <- microViz::ibd %>%
  tax_filter(min_prevalence = 2) %>%
  tax_fix() %>%
  phyloseq_validate()
```

Use
[`comp_barplot()`](https://david-barnett.github.io/microViz/reference/comp_barplot.md)
to compare microbial compositions across samples. Start with a [simple
barplot](#quick-example-barplot), then explore [colours and taxon
selection](#customising-the-barplot), [ways to compare
groups](#pooling-faceting-or-grouping) or [sample
ordering](#sorting-the-barplot).

## Quick example barplot

Each bar shows the relative abundances of genera in one sample from a
female participant in an inflammatory bowel disease study. By default,
the eight genera with the highest total counts across these samples get
their own colours. The rest share a single “Other” segment.

``` r

pseq %>%
  ps_filter(gender == "female") %>%
  comp_barplot(tax_level = "Genus") +
  coord_flip() # horizontal bars are often more readable
#> Registered S3 method overwritten by 'seriation':
#>   method         from 
#>   reorder.hclust vegan
```

![](compositions_files/figure-html/simple-1.png)

## Customising the barplot

### comp_barplot arguments

The output of comp_barplot can be customised in several ways. See the
comment alongside each argument for an explanation of its effect.

``` r

pseq %>%
  ps_filter(gender == "female") %>%
  comp_barplot(
    tax_level = "Genus",
    label = "DiseaseState", # name an alternative variable to label axis
    n_taxa = 15, # give more taxa unique colours
    taxon_renamer = function(x) stringr::str_replace_all(x, "_", " "), # remove underscores
    other_name = "Other genera", # set custom name for the "other" category
    merge_other = FALSE, # show separate segments within "Other genera"
    bar_width = 0.7, # reduce the bar width to 70% of one row
    bar_outline_colour = "grey5" # is the default (use NA to remove outlines)
  ) +
  coord_flip()
```

![](compositions_files/figure-html/unnamed-chunk-3-1.png)

Here the genera in “Other genera” share a colour but contribute
separately to the [similarity calculation](#sorting-by-similarity). With
the default `merge_other = TRUE`, they contribute as one group.

### Colour palette customisation

The order of colours can make neighbouring segments easier to
distinguish. The default palette from
[`distinct_palette()`](https://david-barnett.github.io/microViz/reference/distinct_palette.md)
starts with pairs of light and dark shades from ColorBrewer’s Paired
palette, followed by Dark2 and additional colours from
[iWantHue](http://medialab.github.io/iwanthue/).

Use
[`tax_palette()`](https://david-barnett.github.io/microViz/reference/tax_palette.md)
to create a named palette you can reuse across plots. Include a colour
for each taxon you want to show separately.

``` r

myPal <- tax_palette(
  data = pseq, rank = "Genus", n = 25, pal = "greenArmytage",
  add = c(Other = "white")
)
tax_palette_plot(myPal)
```

![](compositions_files/figure-html/unnamed-chunk-4-1.png)

``` r

# Override existing values
myPal["Bacteroides"] <- "grey75"
myPal["Streptococcus"] <- "black"
myPal["Klebsiella"] <- "darkorange"
# Add more values
myPal["Enterobacteriaceae Family"] <- "hotpink"
tax_palette_plot(myPal)
```

![](compositions_files/figure-html/unnamed-chunk-5-1.png)

``` r

pseq %>%
  ps_filter(gender == "female") %>%
  comp_barplot(
    tax_level = "Genus", palette = myPal,
    n_taxa = 12, other_name = "Other", merge_other = FALSE
  ) +
  coord_flip()
```

![](compositions_files/figure-html/unnamed-chunk-6-1.png)

### Alternative taxa ordering

By default taxa are ordered by overall `sum` of their counts across all
samples in your dataset. You can sort taxa by another function, such as
`prev` for prevalence.

``` r

pseq %>%
  ps_filter(gender == "male") %>%
  comp_barplot(tax_level = "Genus", tax_order = prev, merge_other = FALSE) +
  coord_flip()
```

![](compositions_files/figure-html/unnamed-chunk-7-1.png)

### Customising taxa order

Supply a vector of taxon names to put those taxa first. For example you
might be particularly interested in the abundance of Proteobacteria
genera in your samples, and want them to appear first, regardless of
their overall abundance.

``` r

interestingGenera <- pseq %>%
  tax_select("Proteobacteria") %>%
  tax_top(n = 10, rank = "Genus")
interestingGenera
#>  [1] "Escherichia/Shigella"      "Klebsiella"                "Haemophilus"              
#>  [4] "Sutterella"                "Enterobacteriaceae Family" "Parasutterella"           
#>  [7] "Cronobacter"               "Comamonadaceae Family"     "Raoultella"               
#> [10] "Proteus"
```

``` r

pseq %>%
  ps_filter(gender == "male") %>%
  tax_sort(by = sum, at = "Genus") %>% # put other taxa in a reasonable order
  comp_barplot(
    tax_level = "Genus", n_taxa = 10, merge_other = FALSE, other_name = "Other",
    palette = distinct_palette(10, pal = "kelly", add = "grey90"),
    tax_order = interestingGenera
  ) +
  coord_flip()
```

![](compositions_files/figure-html/unnamed-chunk-9-1.png)

### Custom taxa order and colour palette

To put *Prevotella* first while keeping the colours in their original
order, change the names on the palette. Then reuse the named palette so
each genus has the same colour across plots.

``` r

customPal <- tax_palette(
  data = pseq, rank = "Genus", pal = "kelly", n = 20, add = c(Other = "white")
)
tax_palette_plot(customPal)

# I'm interested in Prevotella, so let's put that first
names(customPal) <- c("Prevotella", setdiff(names(customPal), "Prevotella"))
tax_palette_plot(customPal)
```

![](compositions_files/figure-html/unnamed-chunk-10-1.png)![](compositions_files/figure-html/unnamed-chunk-10-2.png)

``` r

pseq %>%
  ps_filter(gender == "female") %>%
  tax_sort(by = sum, at = "Genus", tree_warn = FALSE) %>%
  comp_barplot(
    tax_level = "Genus", merge_other = FALSE,
    n_taxa = 12,
    other_name = "Other", # must match a name in palette
    tax_order = names(customPal),
    palette = customPal
  ) +
  coord_flip()
```

![](compositions_files/figure-html/unnamed-chunk-11-1.png)

Let’s look at the abundance of these same genera in a separate dataset.

``` r

data("shao19")
shao19 %>%
  ps_filter(family_role == "mother", age == 38) %>%
  tax_sort(by = sum, at = "genus", tree_warn = FALSE) %>%
  comp_barplot(
    tax_level = "genus", n_taxa = 12, other_name = "Other", merge_other = FALSE,
    tax_order = names(customPal), palette = customPal
  ) +
  coord_flip()
#> Warning in tax_reorder(ps, tax_order = tax_order, tree_warn = FALSE, ignore = other_name): 5 taxa
#> specified in tax_order are not in phyloseq ps: they are ignored
```

![](compositions_files/figure-html/unnamed-chunk-12-1.png)

Not all the genera will be present in the other dataset, so we get a
warning. Notice also that whilst the genus-colour pairings are the same,
the legends are not identical, because the taxa that are not in this 2nd
set don’t appear in its legend.

### Merging phyloseq objects to compare them

To compare microbial compositions across studies, it helps to show the
same taxa in the same colours. One way to do this is to aggregate both
datasets at a common taxonomic rank, such as Class, and merge them.

Differences in methods, such as primer choice, may still affect the
observed abundances.

``` r

dataset1 <- ps_filter(pseq, gender == "female")
dataset2 <- ps_filter(shao19, family_role == "mother", age == 38)

# first make sure the rank_names are the same format (e.g. both lowercase)
colnames(dataset1@tax_table) <- rank_names(dataset1) %>% tolower()

# remove ranks that are not shared
dataset1 <- dataset1 %>% tax_mutate(kingdom = NULL)

# create a dataset ID variable to distinguish the two datasets after merging
dataset1 <- dataset1 %>% ps_mutate(dataset = "IBD study")
dataset2 <- dataset2 %>% ps_mutate(dataset = "Birth cohort mothers")

# aggregate and merge
combined <- phyloseq::merge_phyloseq(
  dataset1 %>% tax_agg("class") %>% ps_get(),
  dataset2 %>% tax_agg("class") %>% ps_get()
)

combined
#> phyloseq-class experiment-level object
#> otu_table()   OTU Table:         [ 28 taxa and 93 samples ]
#> sample_data() Sample Data:       [ 93 samples by 26 sample variables ]
#> tax_table()   Taxonomy Table:    [ 28 taxa by 2 taxonomic ranks ]
```

Now we can plot the two datasets in separate facets of the same plot.

``` r

combined %>%
  comp_barplot("class", facet_by = "dataset", n_taxa = 12) +
  coord_flip()
```

![](compositions_files/figure-html/unnamed-chunk-14-1.png)

Use `group_by` to return a separate plot for each dataset.

``` r

plots <- combined %>% comp_barplot("class", n_taxa = 12, group_by = "dataset")

# combine plots with shared legend
patchwork::wrap_plots(plots, nrow = 2, guides = "collect") &
  theme(axis.ticks.x = element_blank(), axis.text.x = element_blank())
```

![](compositions_files/figure-html/unnamed-chunk-15-1.png)

### Alphabetical top taxa

Sometimes you might prefer the top taxa to be shown in alphabetical
order.

``` r

# set up for alphabetical sorting
topTaxa <- pseq %>%
  ps_filter(gender == "male") %>%
  tax_top(n = 9, rank = "Genus") %>%
  sort() # this makes them alphabetical

# plot with alphabetical sorting
pseq %>%
  ps_filter(gender == "male") %>%
  tax_sort(by = sum, at = "Genus") %>% # this orders all genera by abundance
  comp_barplot(
    tax_order = topTaxa, # this brings the named taxa to the front
    tax_level = "Genus", n_taxa = 9, merge_other = FALSE, other_name = "Other"
  ) +
  coord_flip()
```

![](compositions_files/figure-html/unnamed-chunk-16-1.png)

To show genera in alphabetical order while keeping the palette’s colour
sequence, sort just the names.

``` r

# don't add an "Other" colour for now
alphaPal <- tax_palette(pseq, pal = "kelly", rank = "Genus", n = 12, add = NA)
names(alphaPal) <- sort(names(alphaPal))
# now add the "Other" colour to the end
alphaPal["Other"] <- "white"
tax_palette_plot(alphaPal)
```

![](compositions_files/figure-html/unnamed-chunk-17-1.png)

``` r

pseq %>%
  ps_filter(gender == "male") %>%
  comp_barplot(
    tax_level = "Genus", n_taxa = 12, merge_other = FALSE,
    other_name = "Other", # must match a name in palette
    tax_order = names(alphaPal), palette = alphaPal
  ) +
  coord_flip()
```

![](compositions_files/figure-html/unnamed-chunk-18-1.png)

### Custom hierarchical sorting and palette

A complex example showing one method for obtaining a hierarchical colour
palette with hues specified by Phylum (or another high rank) and shades
of the hue specified by Family (or another low rank).

``` r

hueRank <- "Phylum"
hueRankPlural <- "Phyla"
shadeRank <- "Family"

# Sort phyloseq at lower, and then higher ranks
pseq2 <- pseq %>%
  ps_filter(gender == "male") %>%
  tax_sort(by = sum, at = shadeRank) %>%
  tax_sort(by = sum, at = hueRank) %>%
  tax_agg(rank = shadeRank)

# Specify number of hues and shades desired
nHues <- 3 # "Other" phyla will be shades of grey
nShades <- 4 # "Other" families will be the lightest shade of each hue

hierarchicalPalInfo <- data.frame(
  hue = as.vector(tt_get(pseq2)[, hueRank]),
  shade = as.vector(tt_get(pseq2)[, shadeRank]),
  counts = taxa_sums(otu_get(pseq2))
)

hierarchicalPalInfo <- hierarchicalPalInfo %>%
  dplyr::mutate(
    hue = forcats::fct_other(
      f = hue, keep = unique(hue)[seq_len(nHues)],
      other_level = paste("Other", hueRankPlural)
    ),
    nChrHue = nchar(as.character(hue)), padHue = max(nChrHue) - nChrHue
  ) %>%
  dplyr::group_by(hue) %>%
  dplyr::mutate(
    shade = forcats::fct_other(
      f = shade, keep = unique(shade)[seq_len(nShades - 1)],
      other_level = "Other"
    )
  ) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(
    nChrShade = nchar(as.character(shade)), padShade = max(nChrShade) - nChrShade,
    Taxa = paste0(hue, ": ", strrep(" ", padHue), shade, strrep(" ", padShade))
  )
```

``` r

hierarchicalPalMatrix <- matrix(
  data = sapply(
    X = seq(from = 30, to = 75, length.out = nShades),
    FUN = function(l) scales::hue_pal(l = l, h.start = 30)(n = nHues)
  ),
  byrow = TRUE, ncol = nHues
)
hierarchicalPalMatrix <- cbind(hierarchicalPalMatrix, grey.colors(n = nShades))

hierarchicalPal <- hierarchicalPalMatrix %>%
  as.vector() %>%
  setNames(unique(hierarchicalPalInfo$Taxa))
```

``` r

tax_palette_plot(hierarchicalPal) +
  theme(axis.text.y.left = element_text(family = "mono"))
```

![](compositions_files/figure-html/unnamed-chunk-21-1.png)

``` r

pseq2 %>%
  ps_get() %>%
  tax_mutate("Phylum: Family" = hierarchicalPalInfo$Taxa, .keep = "none") %>%
  comp_barplot(
    tax_level = "Phylum: Family", n_taxa = length(hierarchicalPal),
    tax_order = "asis", palette = hierarchicalPal, bar_width = 0.975
  ) +
  coord_flip() +
  theme(legend.text = element_text(family = "mono")) # for text alignment
```

![](compositions_files/figure-html/unnamed-chunk-22-1.png)

## Pooling, faceting or grouping?

### Pooling counts

I generally recommend plotting individual samples. Pooling counts or
averaging sample proportions to show one bar per group hides both the
variation within each group and any imbalance in group sizes. The
resulting bar may look very different from any individual sample.

Here we use
[`phyloseq::merge_samples()`](https://rdrr.io/pkg/phyloseq/man/merge_samples-methods.html)
to sum the counts across samples in each group.
[`comp_barplot()`](https://david-barnett.github.io/microViz/reference/comp_barplot.md)
then displays the relative abundances of the pooled counts. Samples with
higher sequencing depth therefore contribute more to the pooled
composition.

``` r

pseq %>%
  ps_select(age, DiseaseState) %>%
  ps_mutate(DiseaseState = factor(DiseaseState)) %>%
  ps_filter(DiseaseState != "IBDundef") %>%
  phyloseq::merge_samples(group = "DiseaseState") %>%
  comp_barplot(
    tax_level = "Genus", n_taxa = 15, bar_width = 0.8,
    sample_order = c("CD", "nonIBD", "UC") # bottom to top after coord_flip()
  ) +
  coord_flip() + labs(x = NULL, y = NULL)
```

![](compositions_files/figure-html/unnamed-chunk-23-1.png)

*Escherichia/Shigella* accounts for about 14% of the pooled counts in
the ulcerative colitis (UC) group. How typical is that figure for an
individual UC sample?

### Faceting

Use `facet_by` to show one bar per sample in a separate panel for each
group. Look at the UC panel first.

``` r

pseq %>%
  ps_filter(DiseaseState != "IBDundef") %>% # only one sample in this group
  # convert DiseaseState into ordered factor to control order of facets
  ps_mutate(
    DiseaseState = factor(DiseaseState, levels = c("UC", "nonIBD", "CD"))
  ) %>%
  comp_barplot(
    tax_level = "Genus", n_taxa = 15,
    bar_outline_colour = NA, facet_by = "DiseaseState"
  ) +
  coord_flip()
```

![](compositions_files/figure-html/unnamed-chunk-24-1.png)

In 22 of the 43 UC samples, *Escherichia/Shigella* accounts for less
than 1% of the counts. In one sample it accounts for nearly 83%. The
pooled bar hides that variation.

To give each group a row with space proportional to its sample count,
add
[`facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html)
to the plot.

``` r

pseq %>%
  ps_filter(DiseaseState != "IBDundef") %>% # only one sample in this group
  # convert DiseaseState into ordered factor to control order of facets
  ps_mutate(
    DiseaseState = factor(DiseaseState, levels = c("UC", "CD", "nonIBD"))
  ) %>%
  comp_barplot(
    tax_level = "Genus", n_taxa = 15,
    sample_order = "bray", bar_outline_colour = NA,
  ) +
  facet_grid(
    rows = vars(DiseaseState),
    scales = "free", space = "free" # give larger groups more space
  ) +
  coord_flip() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
```

![](compositions_files/figure-html/unnamed-chunk-25-1.png)

### Grouping

Use `group_by` to return a separate ggplot for each group with
consistent taxon colours. You can keep the plots separate or combine
them with `patchwork`.

With `facet_by`, samples are ordered by similarity across the whole
dataset. With `group_by`, samples are ordered independently within each
group.

``` r

plot_list <- pseq %>%
  ps_filter(DiseaseState != "IBDundef") %>%
  comp_barplot(n_taxa = 15, tax_level = "Genus", group_by = "DiseaseState")

# Plot them side by side with the patchwork package.
patch <- patchwork::wrap_plots(plot_list, nrow = 1, guides = "collect")
patch & coord_flip() # make all plots horizontal (note: use & instead of +)
```

![](compositions_files/figure-html/unnamed-chunk-26-1.png)

To change just one plot, use `[[` to extract it and put it back after
editing. For example, reverse the sample order in the second plot.
Samples are mapped to the x-axis before
[`coord_flip()`](https://ggplot2.tidyverse.org/reference/coord_flip.html)
turns the bars sideways.

``` r

patch[[2]] <- patch[[2]] + scale_x_discrete(limits = rev)
#> Scale for x is already present.
#> Adding another scale for x, which will replace the existing scale.
```

Use `&` to apply the same theme to all plots.

See <https://patchwork.data-imaginist.com/index.html> for more examples
of arranging multiple plots.

``` r

patch &
  coord_flip() & labs(x = NULL, y = NULL) &
  theme(
    axis.text.y = element_text(size = 5),
    legend.text = element_text(size = 8)
  ) &
  plot_annotation(
    title = "Microbial composition across disease groups",
    caption = "Each bar represents one sample.",
    theme = theme(plot.title = element_text(size = 14, face = "bold"))
  )
```

![](compositions_files/figure-html/unnamed-chunk-28-1.png)

## Sorting the barplot

### Sorting by similarity

Sorting the samples on compositional barplots by similarity can make
patterns in the data much easier to see. Check out this unsorted version
of the first barplot in this article.

``` r

pseq %>%
  ps_filter(gender == "female") %>%
  comp_barplot(tax_level = "Genus", sample_order = "asis") +
  coord_flip() +
  ggtitle("Samples in their original order")
```

![](compositions_files/figure-html/unnamed-chunk-29-1.png)

Bray–Curtis dissimilarity and Ward’s clustering with optimal leaf
ordering generally work well. Try other combinations with `sample_order`
and `seriate_method`.

By default, samples are ordered by similarity after merging taxa into
“Other”. Changing `n_taxa` can therefore change the sample order.

Compare the default with ordering before merging
(`order_with_all_taxa = TRUE`) and keeping taxa separate
(`merge_other = FALSE`). Here the last two plots have the same sample
order.

``` r

pseq %>%
  ps_filter(gender == "female") %>%
  comp_barplot(tax_level = "Genus") +
  coord_flip() +
  ggtitle("Samples sorted AFTER merging 'other' taxa")
```

![](compositions_files/figure-html/unnamed-chunk-30-1.png)

``` r

pseq %>%
  ps_filter(gender == "female") %>%
  comp_barplot(tax_level = "Genus", order_with_all_taxa = TRUE) +
  coord_flip() +
  ggtitle("Samples sorted BEFORE merging 'other' taxa")
```

![](compositions_files/figure-html/unnamed-chunk-31-1.png)

``` r

pseq %>%
  ps_filter(gender == "female") %>%
  comp_barplot(tax_level = "Genus", merge_other = FALSE) +
  coord_flip() +
  ggtitle("'other' taxa not merged")
```

![](compositions_files/figure-html/unnamed-chunk-32-1.png)

**Note:** Sample ordering uses counts by default, even though the bars
show relative abundances. To use relative abundances for ordering too,
set `tax_transform_for_ordering = "compositional"`.

### Sorting by one taxon

To order samples by the relative abundance of Firmicutes, use
[`ps_arrange()`](https://david-barnett.github.io/microViz/reference/ps_arrange.md)
on the transformed abundance table. Set `sample_order = "asis"` to keep
that order.

``` r

pseq %>%
  tax_agg("Phylum") %>%
  tax_transform("compositional") %>%
  ps_arrange(desc(Firmicutes), .target = "otu_table") %>%
  comp_barplot(tax_level = "Phylum", sample_order = "asis", counts_warn = FALSE) +
  coord_flip()
```

![](compositions_files/figure-html/unnamed-chunk-33-1.png)

### Sorting by time

To compare repeated samples, give each infant a separate panel and plot
age on the x-axis. With `x = "infant_age"`, the factor levels set the
order of visits. Set them once so the days stay in chronological order
even when we reorder the infants.

``` r

data("shao19")

days <- c(4, 7, 21)
ps <- shao19 %>%
  ps_mutate(family_id = as.numeric(family_id)) %>%
  ps_filter(family_role == "child", family_id < 30, infant_age %in% days) %>%
  ps_mutate(infant_age = factor(infant_age, levels = days))
```

Add
[`facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
separately to keep the same age positions in every panel, including when
a visit is missing. The built-in `facet_by` option uses free scales.

``` r

ps %>%
  comp_barplot(
    tax_level = "genus", sample_order = "asis", bar_width = 0.7,
    merge_other = FALSE, x = "infant_age"
  ) +
  facet_wrap(
    facets = vars(family_id), labeller = as_labeller(~ paste("Infant", .))
  ) +
  theme_bw() + # slightly clearer axes for facets
  labs(x = "Age (days)", y = "Relative Abundance", fill = "Genus") +
  scale_y_continuous(
    expand = expansion(add = c(0, 0.1)), # axis starts exactly at 0
    labels = scales::label_percent()
  )
```

![](compositions_files/figure-html/unnamed-chunk-35-1.png)

To order infants roughly by similarity, first order the samples with
[`ps_seriate()`](https://david-barnett.github.io/microViz/reference/ps_seriate.md).
Each infant’s first appearance in that order determines the position of
their panel.

``` r

ps %>%
  ps_seriate(rank = "genus") %>%
  ps_mutate(family_id = factor(family_id, levels = unique(family_id))) %>%
  comp_barplot(
    tax_level = "genus", sample_order = "asis", bar_width = 0.7,
    x = "infant_age"
  ) +
  facet_wrap(
    facets = vars(family_id), labeller = as_labeller(~ paste("Infant", .))
  ) +
  theme_bw() + # slightly clearer axes for facets
  labs(x = "Age (days)", y = "Relative Abundance") +
  scale_y_continuous(
    expand = expansion(add = c(0, 0.1)), # axis starts exactly at 0
    labels = scales::label_percent()
  )
```

![](compositions_files/figure-html/unnamed-chunk-36-1.png)

An alternative way to present grouped repeated samples.

``` r

ps %>%
  ps_arrange(family_id) %>%
  ps_mutate(
    family_id = paste("Infant", family_id), # better labels
    family_id = factor(family_id, rev(unique(family_id))) # fix plot order
  ) %>%
  comp_barplot(
    tax_level = "genus", bar_width = 0.7, sample_order = "asis", # don't sort
    x = "family_id"
  ) +
  facet_wrap(
    facets = vars(infant_age), labeller = as_labeller(~ paste("Age", ., "days")),
    scales = "fixed"
  ) +
  coord_flip() +
  labs(x = "Infant ID", y = "Relative abundance") +
  scale_y_continuous(expand = expansion(add = c(0, 0.05))) + # axis starts exactly at 0
  theme_bw() + # slightly clearer axes for facets
  theme(panel.spacing.x = unit(6, "mm")) # space for non-overlapping axis numbers
```

![](compositions_files/figure-html/unnamed-chunk-37-1.png)

### Faceting by timepoint and another variable

``` r

# prepare arbitrary subset of dataset
data("dietswap", package = "microbiome")
psD <- dietswap %>% ps_filter(group == "DI")
```

Grid faceting to separate samples by timepoint and another grouping
variable, whilst keeping subjects’ samples paired.

``` r

psD %>%
  comp_barplot(
    tax_level = "Genus", n_taxa = 10, sample_order = "asis",
    bar_width = 0.7, x = "subject",
    merge_other = FALSE, bar_outline_colour = "grey25"
  ) +
  facet_grid(
    cols = vars(timepoint.within.group), rows = vars(nationality),
    scales = "free_y", # this only frees y scale per row in grid faceting
    space = "free_y" # allows bars to be same size by freeing facet heights
  ) +
  scale_x_discrete(limits = rev) + # reverses order: top-down alphabetical
  coord_flip()
```

![](compositions_files/figure-html/unnamed-chunk-38-1.png)

We can use the same first-appearance rule to order subjects roughly by
similarity.

``` r

psD %>%
  ps_seriate(rank = "Genus") %>%
  ps_mutate(subject = factor(subject, levels = unique(subject))) %>%
  comp_barplot(
    tax_level = "Genus", n_taxa = 10, sample_order = "asis",
    bar_width = 0.7, x = "subject",
    merge_other = FALSE, bar_outline_colour = "grey25"
  ) +
  facet_grid(
    cols = vars(timepoint.within.group), rows = vars(nationality),
    labeller = labeller(.cols = as_labeller(~ paste("Timepoint", .))),
    scales = "free_y", # this only frees y scale per row in grid faceting
    space = "free_y" # allows bars to be same size by freeing facet heights
  ) +
  theme(text = element_text(size = 10), panel.spacing.x = unit(5, "mm")) +
  coord_flip()
```

![](compositions_files/figure-html/unnamed-chunk-39-1.png)

Faceted by timepoint and **grouped** by nationality.

``` r

times_list <- psD %>%
  ps_seriate(rank = "Genus") %>% # can help for approximate subject sorting
  ps_mutate(subject = factor(subject, levels = unique(subject))) %>%
  comp_barplot(
    tax_level = "Genus", n_taxa = 11,
    sample_order = "asis", # sorting samples here won’t change the bar order
    group_by = "nationality", bar_width = 0.7, x = "subject",
    merge_other = FALSE, bar_outline_colour = "grey25"
  )

times_list %>%
  patchwork::wrap_plots(guides = "collect", heights = c(7, 6)) &
  facet_wrap(~timepoint.within.group, nrow = 1) &
  ylab("Relative abundance") &
  coord_flip() &
  theme(text = element_text(size = 10), panel.spacing.x = unit(5, "mm"))
```

![](compositions_files/figure-html/unnamed-chunk-40-1.png)

## Session info

``` r

devtools::session_info()
#> ─ Session info ───────────────────────────────────────────────────────────────────────────────────
#>  setting  value
#>  version  R version 4.6.2 (2026-10-29)
#>  os       Ubuntu 26.04.1 LTS
#>  system   x86_64, linux-gnu
#>  ui       X11
#>  language en
#>  collate  C.UTF-8
#>  ctype    C.UTF-8
#>  tz       UTC
#>  date     2026-12-22
#>  pandoc   3.8.3 @ /opt/hostedtoolcache/pandoc/3.8.3/x64/ (via rmarkdown)
#>  quarto   NA
#> 
#> ─ Packages ───────────────────────────────────────────────────────────────────────────────────────
#>  package      * version  date (UTC) lib source
#>  ade4           1.7-24   2026-03-21 [1] RSPM
#>  ape            5.8-1    2024-12-16 [1] RSPM
#>  Biobase        2.72.0   2026-04-28 [1] Bioconduc~
#>  BiocGenerics   0.58.1   2026-05-14 [1] Bioconduc~
#>  biomformat     1.40.0   2026-04-28 [1] Bioconduc~
#>  Biostrings     2.80.2   2026-09-02 [1] Bioconduc~
#>  bslib          0.12.0   2026-08-04 [1] RSPM
#>  ca             0.72     2026-09-13 [1] RSPM
#>  cachem         1.1.0    2024-05-16 [1] RSPM
#>  cli            3.6.6    2026-04-09 [1] RSPM
#>  cluster        2.1.8.3  2026-07-30 [3] CRAN (R 4.6.2)
#>  codetools      0.2-20   2024-03-31 [3] CRAN (R 4.6.2)
#>  crayon         1.5.3    2024-06-20 [1] RSPM
#>  data.table     1.18.6.1 2026-08-24 [1] RSPM
#>  desc           1.4.3    2023-12-10 [1] RSPM
#>  devtools       2.5.2    2026-04-30 [1] RSPM
#>  digest         0.6.39   2025-11-19 [1] RSPM
#>  dplyr          1.2.1    2026-04-03 [1] RSPM
#>  ellipsis       0.3.3    2026-04-04 [1] RSPM
#>  evaluate       1.0.5    2025-08-27 [1] RSPM
#>  farver         2.1.2    2024-05-13 [1] RSPM
#>  fastmap        1.2.0    2024-05-15 [1] RSPM
#>  forcats        1.0.1    2025-09-25 [1] RSPM
#>  foreach        1.5.2    2022-02-02 [1] RSPM
#>  fs             2.1.0    2026-04-18 [1] RSPM
#>  generics       0.1.4    2025-05-09 [1] RSPM
#>  ggplot2      * 4.0.5    2026-12-03 [1] RSPM
#>  glue           1.8.1    2026-04-17 [1] RSPM
#>  gtable         0.3.6    2024-10-25 [1] RSPM
#>  htmltools      0.5.9    2025-12-04 [1] RSPM
#>  htmlwidgets    1.6.4    2023-12-06 [1] RSPM
#>  igraph         2.3.4    2026-09-30 [1] RSPM
#>  IRanges        2.46.0   2026-04-28 [1] Bioconduc~
#>  iterators      1.0.14   2022-02-05 [1] RSPM
#>  jquerylib      0.1.4    2021-04-26 [1] RSPM
#>  jsonlite       2.0.0    2025-03-27 [1] RSPM
#>  knitr          1.52     2026-09-06 [1] RSPM
#>  labeling       0.4.3    2023-08-29 [1] RSPM
#>  lattice        0.23-1   2026-08-12 [3] CRAN (R 4.6.2)
#>  lifecycle      1.0.5    2026-01-08 [1] RSPM
#>  magrittr       2.0.5    2026-04-04 [1] RSPM
#>  MASS           7.3-66   2026-07-15 [3] CRAN (R 4.6.2)
#>  Matrix         1.7-6    2026-07-25 [3] CRAN (R 4.6.2)
#>  memoise        2.0.1    2021-11-26 [1] RSPM
#>  mgcv           1.9-4    2025-11-07 [3] CRAN (R 4.6.2)
#>  microbiome     1.34.0   2026-04-28 [1] Bioconduc~
#>  microViz     * 0.13.6   2026-12-22 [1] local
#>  multtest       2.68.0   2026-04-28 [1] Bioconduc~
#>  nlme           3.1-171  2026-09-01 [3] CRAN (R 4.6.2)
#>  otel           0.3.0    2026-11-07 [1] RSPM
#>  patchwork    * 1.3.2    2025-08-25 [1] RSPM
#>  permute        0.10-1   2026-11-19 [1] RSPM
#>  phyloseq     * 1.56.0   2026-04-28 [1] Bioconduc~
#>  pillar         1.11.1   2025-09-17 [1] RSPM
#>  pkgbuild       1.4.8    2025-05-26 [1] RSPM
#>  pkgconfig      2.0.3    2019-09-22 [1] RSPM
#>  pkgdown        2.2.1    2026-07-07 [1] RSPM
#>  pkgload        1.5.3    2026-06-15 [1] RSPM
#>  plyr           1.8.9    2023-10-02 [1] RSPM
#>  purrr          1.3.0    2026-12-15 [1] RSPM
#>  R6             2.6.1    2025-02-15 [1] RSPM
#>  ragg           1.6.0    2026-12-09 [1] RSPM
#>  RColorBrewer   1.1-3    2022-04-03 [1] RSPM
#>  Rcpp           1.1.2    2026-07-05 [1] RSPM
#>  registry       0.5-1    2019-03-05 [1] RSPM
#>  reshape2       1.4.5    2025-11-12 [1] RSPM
#>  rlang          1.3.0    2026-07-05 [1] RSPM
#>  rmarkdown      2.32     2026-09-01 [1] RSPM
#>  Rtsne          0.17     2023-12-07 [1] RSPM
#>  S4Vectors      0.50.3   2026-09-16 [1] Bioconduc~
#>  S7             1.0.1    2026-12-04 [1] RSPM
#>  sass           0.5.0    2026-11-20 [1] RSPM
#>  scales         1.4.0    2025-04-24 [1] RSPM
#>  Seqinfo        1.2.0    2026-04-28 [1] Bioconduc~
#>  seriation      1.6.0    2026-10-07 [1] RSPM
#>  sessioninfo    1.2.4    2026-06-04 [1] RSPM
#>  stringi        1.8.9    2026-08-04 [1] RSPM
#>  stringr        1.6.0    2025-11-04 [1] RSPM
#>  survival       3.8-12   2026-09-09 [3] CRAN (R 4.6.2)
#>  systemfonts    1.3.6    2026-12-10 [1] RSPM
#>  textshaping    1.1.0    2026-11-20 [1] RSPM
#>  tibble         3.3.1    2026-01-11 [1] RSPM
#>  tidyr          1.3.2    2025-12-19 [1] RSPM
#>  tidyselect     1.2.1    2024-03-11 [1] RSPM
#>  TSP            1.3.0    2026-11-13 [1] RSPM
#>  usethis        3.2.2    2026-09-10 [1] RSPM
#>  vctrs          0.7.4    2026-12-10 [1] RSPM
#>  vegan          2.7-8    2026-11-18 [1] RSPM
#>  withr          3.0.3    2026-06-19 [1] RSPM
#>  xfun           0.64     2026-12-17 [1] RSPM
#>  XVector        0.52.0   2026-04-28 [1] Bioconduc~
#>  yaml           2.3.12   2025-12-10 [1] RSPM
#> 
#>  [1] /home/runner/work/_temp/Library
#>  [2] /opt/R/4.6.2/lib/R/site-library
#>  [3] /opt/R/4.6.2/lib/R/library
#>  * ── Packages attached to the search path.
#> 
#> ──────────────────────────────────────────────────────────────────────────────────────────────────
```
