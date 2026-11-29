#' Plotting helpers: Nature-aligned theme + canonical save_plot().
#'
#' Sourced via analysis/util/setup.R, which also calls theme_set(theme_paper())
#' so every ggplot inherits this theme unless a script overrides it.
#' Do not source this file directly.
#'
#' Figure widths follow Nature's artwork guide
#' (https://www.nature.com/nature/for-authors/final-submission):
#'   single   89 mm  (1-column)
#'   one_half 136 mm (1.5-column)
#'   full     183 mm (2-column / full page; the default)
#' Maximum page depth is 247 mm. Text in figures is 5–7 pt Helvetica.

# Nature print sizes (millimetres).
FIG_WIDTH_MM <- c(
    single   = 89,
    one_half = 136,
    full     = 183,
    double   = 183,  # alias of full
    wide     = 270   # SI multi-country grids only; wider than a Nature page
)
FIG_HEIGHT_MAX_MM <- 247

# Colour palette for Nature-aligned figures.
COLOUR_PALETTE <- c(
    '#e64b35', # red
    '#4dbbd5', # blue
    '#00a087', # green
    '#3c5488', # purple
    '#f39b7f',  # orange
    '#b09c85ff' # brown
)

CONSONANCE_COLOURS <- c('Consonance' = COLOUR_PALETTE[2], 'Dissonance' = COLOUR_PALETTE[1])
RIVER_COLOURS <- c('Down River' = COLOUR_PALETTE[3], 'Up River' = COLOUR_PALETTE[4])
ONLINE_SMALL_SCALE_COLOURS <- c('Online' = COLOUR_PALETTE[4], 'Small-scale' = COLOUR_PALETTE[1])


#' Default ggplot theme for the project (Nature figure style).
#'
#' Sans-serif 7 pt body / 6 pt annotations / 9 pt bold panel tags, thin black
#' axes, no grid, no grey facet strips. Applied globally from setup.R.
theme_paper <- function(base_size = 7, base_family = 'Helvetica') {
    theme_classic(base_size = base_size, base_family = base_family) +
    theme(
        text             = element_text(family = base_family, size = base_size, colour = 'black'),
        axis.line        = element_line(colour = 'black', linewidth = 0.3),
        axis.ticks       = element_line(colour = 'black', linewidth = 0.3),
        axis.ticks.length = unit(1, 'mm'),
        axis.text        = element_text(family = base_family, size = base_size - 1, colour = 'black'),
        axis.title       = element_text(family = base_family, size = base_size, colour = 'black'),
        plot.title       = element_text(family = base_family, size = base_size, hjust = 0.5,
                                        margin = margin(b = 1.5, unit = 'mm')),
        plot.subtitle    = element_text(family = base_family, size = base_size - 1, hjust = 0.5),
        plot.caption     = element_text(family = base_family, size = 5, colour = 'grey30', hjust = 0),
        plot.tag         = element_text(family = base_family, size = 9, face = 'bold'),
        plot.tag.position = 'topleft',
        legend.title     = element_text(family = base_family, size = base_size),
        legend.text      = element_text(family = base_family, size = base_size - 1),
        legend.key       = element_blank(),
        legend.key.size  = unit(3.5, 'mm'),
        legend.background     = element_blank(),
        legend.box.background = element_blank(),
        strip.background = element_blank(),
        strip.text       = element_text(family = base_family, size = base_size, colour = 'black'),
        plot.background  = element_rect(fill = 'transparent', colour = NA),
        panel.background = element_rect(fill = 'transparent', colour = NA),
        panel.grid       = element_blank(),
        plot.margin      = margin(2, 2, 2, 2, unit = 'mm')
    )
}


#' Save a ggplot to figures/<plot_name>.{png,pdf,svg}.
#'
#' Width and height are millimetres. Default width is Nature full page
#' (183 mm). Pass `size` for a named preset, or `width` for an explicit
#' millimetre value (overrides `size`).
#'
#' @param plot_name Path relative to figures/, without extension.
#' @param size One of "single" (89 mm), "one_half" (136 mm), "full"/"double"
#'   (183 mm), "wide" (270 mm, SI grids), or "custom" (requires `width`).
#' @param width,height Plot size in millimetres. `width` overrides `size`.
#' @param pdf,svg Whether to also write the vector format alongside the PNG.
#' @param dpi Raster resolution (Nature minimum is 300).
#' @param plot The ggplot to save (defaults to last_plot()).
save_plot <- function(plot_name,
                      size   = 'full',
                      width  = NULL,
                      height = 90,
                      pdf    = FALSE,
                      svg    = FALSE,
                      dpi    = 300,
                      plot   = last_plot()) {
    # Graphics devices pass the filename through C sprintf for page numbering,
    # so a stray '%' (e.g. a forgotten sprintf) can segfault R rather than error.
    if (grepl('%', plot_name, fixed = TRUE)) {
        stop(sprintf("plot_name contains '%%': '%s'. Did you forget sprintf()?",
                     plot_name))
    }

    figures_root <- 'figures'
    base_name    <- file.path(figures_root, plot_name)
    dir.create(dirname(base_name), recursive = TRUE, showWarnings = FALSE)

    if (!is.null(width)) {
        plot_width <- width
    } else if (identical(size, 'custom')) {
        stop('For size = "custom", please specify width in millimetres.')
    } else if (size %in% names(FIG_WIDTH_MM)) {
        plot_width <- unname(FIG_WIDTH_MM[[size]])
    } else {
        stop(sprintf("Unknown size '%s'. Use %s, or pass width in mm.",
                     size, paste(names(FIG_WIDTH_MM), collapse = ', ')))
    }

    if (height > FIG_HEIGHT_MAX_MM) {
        warning(sprintf('height = %s mm exceeds Nature page depth (%s mm).',
                        height, FIG_HEIGHT_MAX_MM))
    }

    message(sprintf('Saving plot to %s  (%s x %s mm)', base_name, plot_width, height))

    base_args <- list(
        plot   = plot,
        width  = plot_width,
        height = height,
        units  = 'mm',
        dpi    = dpi
    )

    if (pdf) {
        do.call(ggsave, c(list(filename = paste0(base_name, '.pdf'), device = 'pdf'),
                          base_args))
    }
    if (svg) {
        do.call(ggsave, c(list(filename = paste0(base_name, '.svg'),
                               device = 'svg', bg = 'transparent'),
                          base_args))
    }
    do.call(ggsave, c(list(filename = paste0(base_name, '.png'),
                           device = 'png', bg = 'transparent'),
                      base_args))

    invisible(NULL)
}


#' Backward-compatible alias used by older script bodies.
plot_save <- save_plot
