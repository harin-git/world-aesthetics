#' Single entry point for every analysis script in this repo.
#'
#' Sourcing this file gives you:
#'   - libraries: tidyverse, patchwork, ggthemes
#'   - shared scientific constants
#'   - helpers from analysis/util/{io, stats, relation, hypothesis, similarity, plotting}.R
#'   - default ggplot theme + colour scales (theme_paper; Nature figure style)
#'
#' Convention: every analysis script should start with
#'     source('analysis/util/setup.R')
#' from the repository root. Data and output paths remain explicit in each
#' analysis script so its inputs and outputs are visible without indirection.

suppressPackageStartupMessages({
    library(tidyverse)
    library(patchwork)
    library(ggthemes)
})

# -----------------------------------------------------------------------------
# Modality constants
# -----------------------------------------------------------------------------

MODALITIES <- c('shape', 'curvature', 'colour', 'chord', 'melody')
SENSE_MODALITIES <- list(
    visual = c('shape', 'curvature', 'colour'),
    auditory = c('chord', 'melody')
)

# National indicators turned into country-pair distances for Fig. 3c.
DEMOGRAPHIC_PREDICTORS <- c('edu', 'glo')

# The six national indicators correlated with hypothesis contrasts
# (Extended Data Fig. 8; panel c of the per-hypothesis figures).
UNIVERSALITY_PREDICTORS <- c('glo', 'hdi', 'urb', 'edu', 'gdp', 'web')

PREDICTOR_LABELS <- c(
    geo  = 'Geography',         glo  = 'KOFGI',
    hdi  = 'HDI',               urb  = 'Urbanisation',
    edu  = 'Education',         gdp  = 'GDP',
    lang = 'Language',          web  = 'Internet Penetration',
    rel  = 'Religion'
)

# Stimulus ranges used by the published 2D KDE maps.
RANGES <- list(
    shape     = c(20, 60),
    curvature = c(-50, 50),
    colour    = c(0, 360),
    chord     = c(60, 75),
    melody    = c(60, 75)
)

# Default kernel-smoother hyperparameters for kernel_smooth().
N_GRID_DEFAULT <- 150
DX_DEFAULT     <- 0.1
L_DEFAULT      <- 1


# -----------------------------------------------------------------------------
# Region facet order (used by 1D / 2D KDE multi-panel plots)
# -----------------------------------------------------------------------------

REGION_LEVELS <- c(
    'Europe & Central Asia',
    'North America',
    'Latin America & Caribbean',
    'Middle East & North Africa',
    'Sub-Saharan Africa',
    'East Asia & Pacific',
    'South Asia',
    'Small-scale',
    'Unknown'
)




# -----------------------------------------------------------------------------
# Source the focused utility modules
# -----------------------------------------------------------------------------

.util_dir <- 'analysis/util'
source(file.path(.util_dir, 'plotting.R'))
source(file.path(.util_dir, 'io.R'))
source(file.path(.util_dir, 'stats.R'))
source(file.path(.util_dir, 'relation.R'))
source(file.path(.util_dir, 'hypothesis.R'))
source(file.path(.util_dir, 'similarity.R'))


# -----------------------------------------------------------------------------
# Default ggplot theme + scales
# -----------------------------------------------------------------------------
# theme_paper() is Nature-aligned (7 pt Helvetica, 183 mm full-width default).
# Scripts should not call theme_minimal() / theme_classic() unless a plot
# genuinely needs a different look.

theme_set(theme_paper())

options(
    ggplot2.discrete.colour = function() scale_colour_calc(),
    ggplot2.discrete.fill   = function() scale_fill_calc(),
    ggplot2.continuous.fill = function() scale_fill_viridis_c(option = 'plasma')
)
