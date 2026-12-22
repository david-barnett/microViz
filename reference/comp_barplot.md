# Plot microbial compositions as stacked bar charts

Visualise the relative abundances of microbial taxa across samples at a
chosen taxonomic rank.

- Highlight the most abundant taxa or select taxa of interest.

- Order samples by similarity or sample metadata.

- Customise taxon colours, sample labels and bar outlines.

- Compare groups using facets or separate plots with consistent taxon
  colours.

## Usage

``` r
comp_barplot(
  ps,
  tax_level,
  n_taxa = 8,
  tax_order = sum,
  merge_other = TRUE,
  taxon_renamer = function(x) identity(x),
  sample_order = "bray",
  order_with_all_taxa = FALSE,
  label = "SAMPLE",
  group_by = NA,
  facet_by = NA,
  bar_width = 1,
  bar_outline_colour = "grey5",
  bar_outline_width = 0.1,
  palette = distinct_palette(n_taxa),
  tax_transform_for_ordering = "identity",
  tax_transform_for_plot = "compositional",
  seriate_method = "OLO_ward",
  keep_all_vars = TRUE,
  interactive = FALSE,
  max_taxa = 10000,
  other_name = "Other",
  x = "SAMPLE",
  counts_warn = TRUE,
  ...
)
```

## Arguments

- ps:

  A phyloseq object, usually containing counts.

- tax_level:

  Taxonomic rank to plot, e.g. `"Genus"`. Use `"unique"` to plot
  individual taxa without aggregation.

- n_taxa:

  Number of taxa to colour individually, starting with the first in
  `tax_order`. Remaining taxa share the colour labelled "Other" by
  default.

- tax_order:

  Order of taxa in the bars and legend.

  - `sum` (default) orders taxa by total abundance across all samples,
    highest first.

  - Supply another function, e.g. `median`, to change how taxa are
    ranked.

  - Supply a vector of two or more taxon names to put those taxa first,
    in the specified order.

  - Use `"asis"` to retain the current taxon order.

  See also
  [`tax_sort()`](https://david-barnett.github.io/microViz/reference/tax_sort.md)
  and
  [`tax_reorder()`](https://david-barnett.github.io/microViz/reference/tax_reorder.md).

- merge_other:

  Taxa beyond the first `n_taxa` share a fill colour and are labelled
  "Other".

  - `TRUE` (default) combines these taxa into a single segment per bar.

  - `FALSE` draws them separately, allowing bar outlines to reveal the
    diversity of taxa within "Other".

- taxon_renamer:

  Function that changes taxon names in the legend, e.g. `toupper`.

- sample_order:

  Order of samples when `x = "SAMPLE"`.

  - `"bray"` (default) orders samples by Bray–Curtis dissimilarity.

  - Choose another distance measure from
    [`dist_calc()`](https://david-barnett.github.io/microViz/reference/dist_calc.md)
    that does not require a phylogenetic tree.

  - Use `"asis"` to keep the current sample order, e.g. after
    [`ps_arrange()`](https://david-barnett.github.io/microViz/reference/ps_arrange.md).

  - For a custom order, supply a character vector of all sample names in
    the desired order.

- order_with_all_taxa:

  If `TRUE`, order samples by similarity before merging taxa into
  "Other", so changing `n_taxa` leaves the sample order unchanged.

- label:

  With `x = "SAMPLE"`, use sample names (default), supply the name of a
  sample variable to change the labels, or use `NULL` to hide them.

- group_by:

  Name of a categorical sample variable. Returns a list of separate
  plots, one per group, with consistent taxon colours. Similarity-based
  ordering is calculated within each group.

- facet_by:

  Name of a categorical sample variable used to split each plot into
  panels. Samples are ordered before the plot is split.

- bar_width:

  Width of each bar. Use a value below `1` to leave gaps between bars.

- bar_outline_colour:

  Colour of the lines separating taxa and samples. Use `NA` to remove
  outlines.

- bar_outline_width:

  Width of the lines separating taxa and samples.

- palette:

  Vector of fill colours in taxon order, with an extra colour for
  "Other" if needed. The default
  [`distinct_palette()`](https://david-barnett.github.io/microViz/reference/distinct_palette.md)
  adds light grey for "Other". To assign colours by taxon name, supply a
  named vector. Use
  [`tax_palette()`](https://david-barnett.github.io/microViz/reference/tax_palette.md)
  to create one from your data and reuse it across plots. The colour for
  "Other" must be named to match `other_name`. For the default label,
  use `add = c(Other = "lightgrey")` in
  [`tax_palette()`](https://david-barnett.github.io/microViz/reference/tax_palette.md).

- tax_transform_for_ordering:

  Transformation applied before ordering samples by similarity. The
  default `"identity"` leaves abundances unchanged. See
  [`tax_transform()`](https://david-barnett.github.io/microViz/reference/tax_transform.md).

- tax_transform_for_plot:

  Transformation used to set bar heights. The default `"compositional"`
  shows relative abundances within each sample. Use `"identity"` to plot
  the supplied abundances directly.

- seriate_method:

  Method used to order samples by similarity. The default `"OLO_ward"`
  uses Ward's hierarchical clustering with optimal leaf ordering. See
  [`ps_seriate()`](https://david-barnett.github.io/microViz/reference/ps_seriate.md).

- keep_all_vars:

  Keep all sample variables in the plot data for later customisation.
  Set to `FALSE` to keep only those used by the plot, which can speed up
  plotting large datasets.

- interactive:

  Set to `TRUE` to add taxon tooltips for use with
  [`ggiraph::girafe()`](https://davidgohel.github.io/ggiraph/reference/girafe.html).

- max_taxa:

  Positive integer. When `merge_other = FALSE`, this limits the number
  of segments per bar and must exceed `n_taxa` to leave room for
  "Other". Taxa beyond the limit are combined into the last segment.

- other_name:

  Label for taxa outside the first `n_taxa`. Defaults to `"Other"`.

- x:

  Variable that positions bars on the x-axis. The default `"SAMPLE"`
  gives each sample its own bar. To show time points within facets, for
  example, use `x = "timepoint"` and `facet_by = "subject"`. If `x`
  names a factor, its levels set the bar order. Check that each x value
  identifies just one sample per panel.

- counts_warn:

  If counts are unavailable when sorting taxa, warn (`TRUE`, default),
  continue silently (`FALSE`) or stop (`"error"`). See
  [`ps_get()`](https://david-barnett.github.io/microViz/reference/psExtra-accessors.md).

- ...:

  Additional arguments passed to
  [`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
  when using `facet_by`, e.g. `ncol = 2`. Facets use free scales. For
  fixed scales, omit `facet_by` and add
  [`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
  to the plot.

## Value

A ggplot object, or a named list of ggplot objects if `group_by` is
supplied. Each list element is named after its group. Use
[`patchwork::wrap_plots()`](https://patchwork.data-imaginist.com/reference/wrap_plots.html)
to arrange the plots together.

## Details

**Taxon selection across groups**

Taxa are aggregated at `tax_level` and ranked across all samples before
splitting into groups. A taxon that is abundant in just one group may
therefore appear in "Other". To highlight it, include it among the first
`n_taxa` names in a custom `tax_order` vector.

**Effect of merging taxa on sample ordering**

By default, Bray–Curtis dissimilarities are calculated after merging
taxa into "Other". Changing `n_taxa` can therefore change the sample
order. Use `order_with_all_taxa = TRUE` to calculate dissimilarities
using all taxa at `tax_level`.

**Transformations for ordering and plotting**

By default, `comp_barplot()` orders samples using the supplied counts,
then converts them to relative abundances for plotting. Differences in
sequencing depth can therefore influence the sample order. To use
relative abundances for ordering too, set
`tax_transform_for_ordering = "compositional"`.

**Grouping and faceting**

Both `group_by` and `facet_by` keep taxon colours consistent across
groups. With `group_by`, samples are ordered by similarity within each
group. With `facet_by`, samples are ordered together before the plot is
split into panels. Use both to split each group's plot into panels.

## See also

[Visualising
compositions](https://david-barnett.github.io/microViz/articles/web-only/compositions.html)
covers custom palettes, sample ordering and comparing groups.

## Examples

``` r
library(ggplot2)
data(dietswap, package = "microbiome")
baseline <- ps_filter(dietswap, timepoint == 1)

# Plot the eight most abundant families
comp_barplot(baseline, tax_level = "Family", label = NULL)
#> Registered S3 method overwritten by 'seriation':
#>   method         from 
#>   reorder.hclust vegan


# Customise the colours and turn the bars sideways
aam <- ps_filter(baseline, nationality == "AAM")
comp_barplot(
  aam, tax_level = "Family", n_taxa = 3,
  palette = distinct_palette(3, pal = "kelly"), taxon_renamer = toupper,
  order_with_all_taxa = TRUE, bar_outline_colour = "white"
) + coord_flip()


# Show individual families within "Other" while keeping the same sample order
comp_barplot(
  aam, tax_level = "Family", n_taxa = 3,
  palette = distinct_palette(3, pal = "kelly"), taxon_renamer = toupper,
  order_with_all_taxa = TRUE, bar_outline_colour = "white",
  merge_other = FALSE
) + coord_flip()


# Highlight two families and group the rest as "Other"
comp_barplot(
  baseline, tax_level = "Family", n_taxa = 2, label = NULL,
  tax_order = c("Clostridium cluster XIVa", "Bacteroidetes")
)


# Order and label samples by subject and time point
dietswap %>%
  ps_filter(nationality == "AAM", group == "DI", sex == "female") %>%
  ps_mutate(visit = interaction(subject, timepoint)) %>%
  ps_arrange(subject, timepoint) %>%
  comp_barplot(
    tax_level = "Family", sample_order = "asis",
    label = "visit", bar_width = 0.8
  ) + coord_flip()


# Compare groups in a single plot
comp_barplot(
  baseline, tax_level = "Family", facet_by = "nationality",
  label = NULL, bar_outline_colour = NA
)


# Order samples separately in each group using Aitchison distance
plots <- comp_barplot(
  baseline, tax_level = "Family", group_by = "nationality",
  sample_order = "aitchison", label = NULL, bar_outline_colour = NA
)
patchwork::wrap_plots(plots, ncol = 1, guides = "collect")
```
