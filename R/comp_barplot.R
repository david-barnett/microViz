#' Plot microbial compositions as stacked bar charts
#'
#' @description
#' Visualise the relative abundances of microbial taxa across samples at a
#' chosen taxonomic rank.
#'
#' - Highlight the most abundant taxa or select taxa of interest.
#' - Order samples by similarity or sample metadata.
#' - Customise taxon colours, sample labels and bar outlines.
#' - Compare groups using facets or separate plots with consistent taxon colours.
#'
#' @details
#' **Taxon selection across groups**
#'
#' Taxa are aggregated at `tax_level` and ranked across all samples before
#' splitting into groups. A taxon that is abundant in just one group may
#' therefore appear in "Other". To highlight it, include it among the
#' first `n_taxa` names in a custom `tax_order` vector.
#'
#' **Effect of merging taxa on sample ordering**
#'
#' By default, Bray–Curtis dissimilarities are calculated after merging
#' taxa into "Other". Changing `n_taxa` can therefore change the sample
#' order. Use `order_with_all_taxa = TRUE` to calculate dissimilarities
#' using all taxa at `tax_level`.
#'
#' **Transformations for ordering and plotting**
#'
#' By default, `comp_barplot()` orders samples using the supplied counts,
#' then converts them to relative abundances for plotting. Differences in
#' sequencing depth can therefore influence the sample order. To use relative
#' abundances for ordering too, set `tax_transform_for_ordering = "compositional"`.
#'
#' **Grouping and faceting**
#'
#' Both `group_by` and `facet_by` keep taxon colours consistent across groups.
#' With `group_by`, samples are ordered by similarity within each group.
#' With `facet_by`, samples are ordered together before the plot is split
#' into panels. Use both to split each group's plot into panels.
#'
#' @param ps
#' A phyloseq object, usually containing counts.
#' @param tax_level
#' Taxonomic rank to plot, e.g. `"Genus"`. Use `"unique"` to plot individual
#' taxa without aggregation.
#' @param n_taxa
#' Number of taxa to colour individually, starting with the first in
#' `tax_order`. Remaining taxa share the colour labelled "Other" by default.
#' @param tax_order
#' Order of taxa in the bars and legend.
#'
#' - `sum` (default) orders taxa by total abundance across all samples, highest first.
#' - Supply another function, e.g. `median`, to change how taxa are ranked.
#' - Supply a vector of two or more taxon names to put those taxa first,
#'   in the specified order.
#' - Use `"asis"` to retain the current taxon order.
#'
#' See also [tax_sort()] and [tax_reorder()].
#' @param merge_other
#' Taxa beyond the first `n_taxa` share a fill colour and are labelled "Other".
#'
#' - `TRUE` (default) combines these taxa into a single segment per bar.
#' - `FALSE` draws them separately, allowing bar outlines to reveal the
#'   diversity of taxa within "Other".
#' @param taxon_renamer
#' Function that changes taxon names in the legend, e.g. `toupper`.
#' @param sample_order
#' Order of samples when `x = "SAMPLE"`.
#'
#' - `"bray"` (default) orders samples by Bray–Curtis dissimilarity.
#' - Choose another distance measure from [dist_calc()] that does not
#'   require a phylogenetic tree.
#' - Use `"asis"` to keep the current sample order, e.g. after [ps_arrange()].
#' - For a custom order, supply a character vector of all sample names
#'   in the desired order.
#' @param order_with_all_taxa
#' If `TRUE`, order samples by similarity before merging taxa into "Other",
#' so changing `n_taxa` leaves the sample order unchanged.
#' @param label
#' With `x = "SAMPLE"`, use sample names (default), supply the name of a
#' sample variable to change the labels, or use `NULL` to hide them.
#' @param group_by
#' Name of a categorical sample variable. Returns a list of separate plots,
#' one per group, with consistent taxon colours. Similarity-based ordering
#' is calculated within each group.
#' @param facet_by
#' Name of a categorical sample variable used to split each plot into panels.
#' Samples are ordered before the plot is split.
#' @param bar_width
#' Width of each bar. Use a value below `1` to leave gaps between bars.
#' @param bar_outline_colour
#' Colour of the lines separating taxa and samples. Use `NA` to remove outlines.
#' @param bar_outline_width
#' Width of the lines separating taxa and samples.
#' @param palette
#' Vector of fill colours in taxon order, with an extra colour for "Other"
#' if needed. The default [distinct_palette()] adds light grey for "Other".
#' To assign colours by taxon name, supply a named vector. Use [tax_palette()]
#' to create one from your data and reuse it across plots. The colour for
#' "Other" must be named to match `other_name`. For the default label, use
#' `add = c(Other = "lightgrey")` in `tax_palette()`.
#' @param tax_transform_for_ordering
#' Transformation applied before ordering samples by similarity.
#' The default `"identity"` leaves abundances unchanged. See [tax_transform()].
#' @param tax_transform_for_plot
#' Transformation used to set bar heights. The default `"compositional"`
#' shows relative abundances within each sample. Use `"identity"` to plot
#' the supplied abundances directly.
#' @param seriate_method
#' Method used to order samples by similarity. The default `"OLO_ward"`
#' uses Ward's hierarchical clustering with optimal leaf ordering.
#' See [ps_seriate()].
#' @param keep_all_vars
#' Keep all sample variables in the plot data for later customisation.
#' Set to `FALSE` to keep only those used by the plot, which can speed up
#' plotting large datasets.
#' @param interactive
#' Set to `TRUE` to add taxon tooltips for use with [ggiraph::girafe()].
#' @param max_taxa
#' Positive integer. When `merge_other = FALSE`, this limits the number of
#' segments per bar and must exceed `n_taxa` to leave room for "Other".
#' Taxa beyond the limit are combined into the last segment.
#' @param other_name
#' Label for taxa outside the first `n_taxa`. Defaults to `"Other"`.
#' @param ...
#' Additional arguments passed to [ggplot2::facet_wrap()] when using
#' `facet_by`, e.g. `ncol = 2`. Facets use free scales. For fixed scales,
#' omit `facet_by` and add [ggplot2::facet_wrap()] to the plot.
#' @param x
#' Variable that positions bars on the x-axis. The default `"SAMPLE"`
#' gives each sample its own bar. To show time points within facets,
#' for example, use `x = "timepoint"` and `facet_by = "subject"`.
#' If `x` names a factor, its levels set the bar order.
#' Check that each x value identifies just one sample per panel.
#' @param counts_warn
#' If counts are unavailable when sorting taxa, warn (`TRUE`, default),
#' continue silently (`FALSE`) or stop (`"error"`). See [ps_get()].
#'
#' @return A ggplot object, or a named list of ggplot objects if `group_by`
#' is supplied. Each list element is named after its group. Use
#' [patchwork::wrap_plots()] to arrange the plots together.
#' @export
#'
#' @seealso
#' [Visualising compositions](https://david-barnett.github.io/microViz/articles/web-only/compositions.html)
#' covers custom palettes, sample ordering and comparing groups.
#'
#' @examples
#' library(ggplot2)
#' data(dietswap, package = "microbiome")
#' baseline <- ps_filter(dietswap, timepoint == 1)
#'
#' # Plot the eight most abundant families
#' comp_barplot(baseline, tax_level = "Family", label = NULL)
#'
#' # Customise the colours and turn the bars sideways
#' aam <- ps_filter(baseline, nationality == "AAM")
#' comp_barplot(
#'   aam, tax_level = "Family", n_taxa = 3,
#'   palette = distinct_palette(3, pal = "kelly"), taxon_renamer = toupper,
#'   order_with_all_taxa = TRUE, bar_outline_colour = "white"
#' ) + coord_flip()
#'
#' # Show individual families within "Other" while keeping the same sample order
#' comp_barplot(
#'   aam, tax_level = "Family", n_taxa = 3,
#'   palette = distinct_palette(3, pal = "kelly"), taxon_renamer = toupper,
#'   order_with_all_taxa = TRUE, bar_outline_colour = "white",
#'   merge_other = FALSE
#' ) + coord_flip()
#'
#' # Highlight two families and group the rest as "Other"
#' comp_barplot(
#'   baseline, tax_level = "Family", n_taxa = 2, label = NULL,
#'   tax_order = c("Clostridium cluster XIVa", "Bacteroidetes")
#' )
#'
#' # Order and label samples by subject and time point
#' dietswap %>%
#'   ps_filter(nationality == "AAM", group == "DI", sex == "female") %>%
#'   ps_mutate(visit = interaction(subject, timepoint)) %>%
#'   ps_arrange(subject, timepoint) %>%
#'   comp_barplot(
#'     tax_level = "Family", sample_order = "asis",
#'     label = "visit", bar_width = 0.8
#'   ) + coord_flip()
#'
#' # Compare groups in a single plot
#' comp_barplot(
#'   baseline, tax_level = "Family", facet_by = "nationality",
#'   label = NULL, bar_outline_colour = NA
#' )
#'
#' # Order samples separately in each group using Aitchison distance
#' plots <- comp_barplot(
#'   baseline, tax_level = "Family", group_by = "nationality",
#'   sample_order = "aitchison", label = NULL, bar_outline_colour = NA
#' )
#' patchwork::wrap_plots(plots, ncol = 1, guides = "collect")
comp_barplot <- function(ps,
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
                         ...) {
  ps <- ps_get(ps)

  if (identical(tax_level, ".Taxon")) {
    stop("'.Taxon' cannot be used as a rank name! You must rename that rank.")
  }
  if (!rlang::is_scalar_integerish(n_taxa) || n_taxa < 1) {
    stop("n_taxa must be a positive integer")
  }
  if (!rlang::is_scalar_integerish(max_taxa) || max_taxa < 1) {
    stop("max_taxa must be a positive integer")
  }
  if (!isTRUE(merge_other) && max_taxa <= n_taxa) {
    stop("max_taxa must be greater than n_taxa when merge_other = FALSE")
  }
  if (!rlang::is_character(sample_order)) {
    stop("sample_order must be character")
  }

  # check phyloseq for common problems (and fix or message about this)
  ps <- psCheckSamdat(ps, verbose = TRUE)
  ps <- psCheckTaxTable(ps, verbose = TRUE, min_tax_length = 3)

  # create a sample names variable if this will be used for labelling
  if (identical(label, "SAMPLE") || identical(x, "SAMPLE")) {
    phyloseq::sample_data(ps)[["SAMPLE"]] <- phyloseq::sample_names(ps)
  }
  if (!is.null(label) && !label %in% phyloseq::sample_variables(ps)) {
    stop('label must be "SAMPLE" or a sample variable name, or NULL for none')
  }
  if (!rlang::is_string(x) || !x %in% phyloseq::sample_variables(ps)) {
    stop('x must be "SAMPLE" or a sample variable name')
  }

  # taxa: aggregate and order for bar ordering and plotting ------------------

  # include "unique" rank when aggregating
  ps <- tax_agg(ps, rank = tax_level, add_unique = TRUE)
  ps <- ps_get(ps)

  if (length(tax_order) == 1) {
    # reorder taxa if tax_order given as a length one rule
    ps <- tax_sort(ps, by = tax_order, use_counts = TRUE, counts_warn = counts_warn)
  } else {
    # reorder taxa if tax_order given as presumably a vector of taxa names
    ps <- tax_reorder(ps, tax_order = tax_order, tree_warn = FALSE, ignore = other_name)
  }

  # create "top" rank ---------------------------------------------------------
  phyloseq::tax_table(ps) <- phyloseq::tax_table(ps) %>%
    tt_add_topN_var(N = n_taxa, other = other_name, varname = ".top")

  # ordering samples up front? -----------------------------------------------
  if (identical(sample_order, "default") || identical(sample_order, "asis")) {
    sample_order <- phyloseq::sample_names(ps) # overwrite so not used as dist
  } else if (length(sample_order) > 1) {
    # sample_order given as vector of names? check all exist as sample names
    checkFixedSampleOrder(ps = ps, sample_order = sample_order)
    ps <- ps_reorder(ps, sample_order = sample_order)
  }

  # drop unused variables if requested ---------------------------------------
  if (identical(keep_all_vars, FALSE)) {
    keptVars <- c(x, label, group_by, facet_by)
    keptVars <- unique(keptVars[!is.na(keptVars)])
    ps <- ps_select(ps, dplyr::all_of(keptVars))
  }

  # create a list of phyloseqs, one per group level in group_by, or just one
  if (is.null(group_by) || rlang::is_na(group_by)) {
    ps_list <- list(ps) # no names
  } else {
    # check grouping variable for NAs and replace with "NA"s
    group_by_var <- phyloseq::sample_data(ps)[[group_by]]
    if (anyNA(group_by_var)) {
      message(
        "Warning: replacing NAs with 'NA's in group_by variable: ", group_by
      )
      phyloseq::sample_data(ps)[[group_by]][is.na(group_by_var)] <- "NA"
    }
    LEVELS <- unique(phyloseq::sample_data(ps)[[group_by]])
    # split phyloseq into multiple phyloseq objects by grouping variable
    ps_list <- lapply(LEVELS, function(level) {
      ps_filter(ps, .data[[group_by]] == level, .keep_all_taxa = TRUE)
      # it is NECESSARY for uniform taxa ordering and colour to keep all taxa.
    })
    names(ps_list) <- LEVELS
  }

  # modify each phyloseq, sort and merge top taxa if appropriate
  ps_list <- lapply(ps_list, function(ps) {
    # possibly calculate sample_order before any merging of "other" category
    if (isTRUE(order_with_all_taxa) && length(sample_order) == 1) {
      ps <- ps_seriate(
        ps = ps, method = seriate_method, dist = sample_order,
        tax_transform = tax_transform_for_ordering
      )
    }

    # merge ".top" rank's `other_name` category into one taxon to allow drawing
    # bar outlines everywhere except within `other_name` category bars
    if (isTRUE(merge_other)) {
      ps <- tax_agg(ps, rank = ".top", force = TRUE, add_unique = TRUE)
      ps <- ps_get(ps)
    } else {
      ps <- taxMaxEnforce(ps = ps, maxTaxa = max_taxa, otherName = other_name)
    }

    # possibly calculate sample_order AFTER any merging of "other" category
    if (isFALSE(order_with_all_taxa) && length(sample_order) == 1) {
      ps <- ps_seriate(
        ps = ps, method = seriate_method, dist = sample_order,
        tax_transform = tax_transform_for_ordering
      )
    }
    return(ps)
  })

  # draw a plot per phyloseq in ps_list
  plots <- lapply(ps_list, function(ps) {
    comp_barplotFixed(
      ps = ps, interactive = interactive,
      tax_transform_for_plot = tax_transform_for_plot,
      palette = palette, taxon_renamer = taxon_renamer,
      bar_width = bar_width, bar_outline_colour = bar_outline_colour,
      bar_outline_width = bar_outline_width, label = label,
      x = x, facet_by = facet_by, tax_level = tax_level, ...
    )
  })

  # return early if no group_by was provided
  if (is.null(group_by) || rlang::is_na(group_by)) {
    return(plots[[1]])
  }

  # otherwise add titles for each group
  plots <- lapply(seq_along(LEVELS), function(level) {
    plots[[level]] + ggplot2::labs(title = LEVELS[[level]])
  })
  names(plots) <- LEVELS
  return(plots)
}

# function to actually create one barplot with fixed taxa levels and palette
# possibly fixed sample order
comp_barplotFixed <- function(ps, interactive,
                              tax_transform_for_plot, palette, taxon_renamer,
                              bar_width, bar_outline_colour, bar_outline_width,
                              label, x, facet_by, tax_level, ...) {
  # sample order was already fixed, so infer it from phyloseq
  sample_order <- unique(phyloseq::sample_names(ps))
  uniqueTaxaOrdered <- unique(phyloseq::tax_table(ps)[, "unique"])
  topTaxaOrdered <- unique(phyloseq::tax_table(ps)[, ".top"])
  # fix taxa colour scheme (colours only applied to top taxa)
  if (identical(names(palette), NULL)) names(palette) <- topTaxaOrdered

  # setup labelling samples -------------------------------------------------
  # establish a SAMPLE labelling function (NULL is none)
  if (!is.null(label) && x == "SAMPLE") {
    labels <- samdatAsDataframe(ps)[[label]]
    names(labels) <- phyloseq::sample_names(ps)
    LABELLER <- function(SAMPLES) {
      lapply(SAMPLES, function(SAMPLE) labels[[SAMPLE]])
    }
  }
  if (is.null(label)) LABELLER <- NULL # will remove labels

  # transform taxa values for display on plot
  ps <- tax_transform(ps, trans = tax_transform_for_plot, keep_counts = FALSE)
  ps <- ps_get(ps, warn = FALSE)

  # prepare dataframe for plot ----------------------------------------------
  # create long dataframe from (compositional) phyloseq
  df <- ps_melt(ps)

  # set fixed order of stacked taxa bars by creating ordered factor
  df[[".Taxon"]] <- factor(df[["unique"]], levels = rev(uniqueTaxaOrdered))

  # # set fixed order of fill colours (for LEGEND ordering!)
  df[[tax_level]] <- factor(df[[".top"]], levels = topTaxaOrdered)
  df[[".top"]] <- NULL

  # set sample order
  df[["SAMPLE"]] <- factor(df[["Sample"]], levels = sample_order)

  # build plot
  p <- ggplot2::ggplot(data = df, mapping = ggplot2::aes(
    x = .data[[x]], y = .data[["Abundance"]],
    fill = .data[[tax_level]], group = .data[[".Taxon"]]
  ))
  if (identical(x, "SAMPLE")) p <- p + ggplot2::xlab(NULL)

  p <- addGeomStackedBars(
    p = p, interactive = interactive, width = bar_width,
    colour = bar_outline_colour, linewidth = bar_outline_width
  )

  # theme plot
  p <- p +
    ggplot2::theme(
      panel.background = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank()
    ) +
    ggplot2::scale_fill_manual(
      values = palette, labels = taxon_renamer, limits = force
    )
  # limits = force is a fix (hopefully temporary) for new ggplot2 behaviour
  # all named values appear in legend even if they don't exist in the data
  # this is a known bug introduced in ggplot2 3.3.4
  # this only matters if named values given for palette, e.g. in ord_explore
  # see https://github.com/tidyverse/ggplot2/issues/4511#issuecomment-866185530
  if (x == "SAMPLE" || is.null(label)) {
    p <- p + ggplot2::scale_x_discrete(labels = LABELLER)
  }

  if (!identical(facet_by, NA)) {
    p <- p + ggplot2::facet_wrap(facets = facet_by, scales = "free", ...)
  }

  return(p)
}

# helper to add geom_col or geom_col_interactive to comp_barplot ggplot
addGeomStackedBars <- function(p, interactive, width, colour, linewidth) {
  args <- list(position = "stack", width = width, colour = colour)
  args[["linewidth"]] <- linewidth
  if (isTRUE(interactive)) {
    fun <- ggiraph::geom_col_interactive
    args[["mapping"]] <- ggplot2::aes(data_id = .data[["unique"]], tooltip = .data[["unique"]])
  } else {
    fun <- ggplot2::geom_col
  }
  return(p + do.call(fun, args))
}

#' Create a new tax_table rank, lumping taxa after first N
#'
#' Same as taxa_names for first N taxa, "other" otherwise.
#' Used in tax_agg and comp_barplot
#' (for when external sorted tax vec given, e.g. for ord_explore)
#'
#' @param tt tax_table, must be ALREADY SORTED
#'
#' @return tax_table with new rank column: "top"
#' @examples
#' data("dietswap", package = "microbiome")
#' taxtab <- phyloseq::tax_table(dietswap)
#' tt_add_topN_var(taxtab, N = 5, other = "whatever")
#' @noRd
tt_add_topN_var <- function(tt, N, other = "other", varname = "top") {
  max_tax <- min(N, phyloseq::ntaxa(tt)) # in case N > number of taxa at rank
  top_taxons <- c(
    phyloseq::taxa_names(tt)[seq_len(max_tax)],
    rep_len(other, length.out = phyloseq::ntaxa(tt) - max_tax)
  )
  top_taxons <- matrix(top_taxons, ncol = 1)
  colnames(top_taxons) <- varname
  ranks <- phyloseq::rank_names(tt)
  # handle case of only rank being "unique"
  # (e.g. if started without tax_table)
  if (identical(ranks, "unique")) {
    tt_out <- cbind(top_taxons, tt)
  } else {
    tt_out <- cbind(
      # new tt except unique col
      tt[, phyloseq::rank_names(tt) != "unique"],
      top_taxons # new top col
    )
    if ("unique" %in% colnames(tt)) {
      # add unique col back on at end if present
      tt_out <- cbind(tt_out, tt[, "unique"])
    }
  }
  tt_out <- phyloseq::tax_table(tt_out)
  return(tt_out)
}

# if sample_order is given as vector of names,
# check they all exist as sample names in phyloseq
checkFixedSampleOrder <- function(ps, sample_order) {
  # check sample_order argument values are all in phyloseq sample names
  if (!all(sample_order %in% phyloseq::sample_names(ps))) {
    notFound <- sample_order[!sample_order %in% phyloseq::sample_names(ps)]
    stop(
      "1 or more of the sample_order values are not phyloseq sample_names:",
      "\n-> '", paste(notFound, collapse = "', '"), "'"
    )
  }
  # check sample_order same length as nsamples
  if (length(sample_order) != phyloseq::nsamples(ps)) {
    stop(
      "Length of sample_order must be 1 or same as number of samples!",
      "\n- phyloseq::nsamples(ps) is: ", phyloseq::nsamples(ps),
      "\n- length(sample_order) is: ", length(sample_order)
    )
  }
}

# enforce max_taxa limit (avoids v.expensive plots in ord_explore)
taxMaxEnforce <- function(ps, maxTaxa, otherName) {
  # aggregate the phyloseq at a high maximum number of displayable taxa
  phyloseq::tax_table(ps) <- tt_add_topN_var(
    tt = phyloseq::tax_table(ps), N = maxTaxa - 1,
    other = otherName, varname = "..sep" # temp variable, can't be "unique"
  )
  ps <- tax_agg(ps, rank = "..sep", force = TRUE, add_unique = TRUE)
  ps <- ps_get(ps)
  ps <- tax_mutate(ps = ps, ..sep = NULL)
  return(ps)
}
