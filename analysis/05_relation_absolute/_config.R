#' Configure relational and absolute marginal estimation.
#'
#' Method: Define fixed bandwidths, domains, breaks, labels, and periodicity
#' for each modality.
#'
#' Inputs:
#'   - None
#' Outputs:
#'   - BANDWIDTH_MULTIPLIERS
#'   - MARGINAL_CONFIG


########################################################
# MARGINAL SETTINGS
########################################################

BANDWIDTH_MULTIPLIERS <- c('0.5h' = 0.5, 'h' = 1, '2h' = 2)

MARGINAL_CONFIG <- list(
    shape = list(
        bandwidth = 0.03,
        relation_range = log(c(0.4, 2.5)),
        relation_breaks = c(-0.8, -0.4, 0, 0.4, 0.8),
        relation_labels = c('-0.8', '-0.4', '0', '0.4', '0.8'),
        relation_label = 'Width/height (log)',
        absolute_range = log(c(23, 57)),
        absolute_breaks = log(c(25, 40, 55)),
        absolute_labels = c('25', '40', '55'),
        absolute_label = 'Size (px; log)',
        absolute_period = NULL
    ),
    curvature = list(
        bandwidth = 5,
        relation_range = c(-100, 100),
        relation_breaks = c(-100, -50, 0, 50, 100),
        relation_labels = waiver(),
        relation_label = 'Control-point diff.',
        absolute_range = c(-50, 50),
        absolute_breaks = c(-50, 0, 50),
        absolute_labels = waiver(),
        absolute_label = 'Control point',
        absolute_period = NULL
    ),
    colour = list(
        bandwidth = 10,
        relation_range = c(0, 180),
        relation_breaks = seq(0, 180, by = 45),
        relation_labels = waiver(),
        relation_label = 'Hue diff. (degrees)',
        absolute_range = c(0, 360),
        absolute_breaks = seq(0, 360, by = 90),
        absolute_labels = waiver(),
        absolute_label = 'Hue (degrees)',
        absolute_period = 360
    ),
    chord = list(
        bandwidth = 0.25,
        relation_range = c(0, 13),
        relation_breaks = c(0, 3, 6, 9, 13),
        relation_labels = waiver(),
        relation_label = 'Interval (semitones)',
        absolute_range = c(61, 74),
        absolute_breaks = c(61, 64, 67, 70, 73),
        absolute_labels = waiver(),
        absolute_label = 'Note (MIDI)',
        absolute_period = NULL
    ),
    melody = list(
        bandwidth = 0.25,
        relation_range = c(-13, 13),
        relation_breaks = seq(-12, 12, by = 4),
        relation_labels = waiver(),
        relation_label = 'Interval (semitones)',
        absolute_range = c(61, 74),
        absolute_breaks = c(61, 64, 67, 70, 73),
        absolute_labels = waiver(),
        absolute_label = 'Note (MIDI)',
        absolute_period = NULL
    )
)
