#' Configure universality hypotheses and sensitivity regions.
#'
#' Method: Define primary candidate boundaries, 25% sensitivity variants, and
#' one-dimensional projections used to annotate marginal-space plots.
#'
#' Inputs:
#'   - None
#' Outputs:
#'   - UNIVERSALITY_REGIONS
#'   - ROI_SENSITIVITY_SETTINGS
#'   - HYPOTHESIS_ROIS


########################################################
# PRIMARY HYPOTHESIS REGIONS
########################################################

UNIVERSALITY_REGIONS <- list(
    shape = list(
        # Square and golden-ratio windows share one +/-6% half-width on the
        # log aspect ratio, keeping each clear of the adjacent rectangles in
        # Fechner's series (6:5 for the square; 3:2 and 23:13 for golden).
        square_target = 0,
        square_tolerance = log(1.06),
        golden_target = log(1.618),
        golden_tolerance = log(1.06),
        size_split = 80
    ),
    curvature = list(
        # Operational low-control-point region, chosen for country/participant coverage rather than as a perceptual straightness threshold.
        # Exact straightness occurs only at (0, 0)
        straight = c(-10, 10),
        straight_sensitivity = c(7.5, 12.5),
        shape_threshold = 25
    ),
    colour = list(
        contrast_split = 90,
        # Equal 45-degree hue bands (one-eighth of the hue circle, as in the
        # eight-hue Berkeley Color Project set) centred on the OKLCH hue
        # angles of Palmer & Schloss's (2010) saturated blue (232 deg) and
        # dark yellow, i.e. mud/olive (93 deg)
        blue = c(210, 255),
        mud = c(70, 115),
        dissonance_target = 15,
        dissonance_tolerance = 5
    ),
    chord = list(
        interval_tolerance = 0.25,
        consonant = c(3, 4, 5, 7, 8, 9, 12),
        dissonant = c(1, 2, 6, 10, 11, 13),
        equal_temperament = 0:15,
        pitch_split = 67.5
    ),
    melody = list(
        # Exclude only near-unisons (< half a semitone), so the minor second
        # counts as a small interval.
        minimum_interval = 0.5,
        small_interval_max = 4.5,
        pitch_split = 67.5
    )
)

########################################################
# SENSITIVITY SETTINGS
########################################################
roi_band <- function(primary, setting) {
    centre <- mean(primary)
    half_width <- diff(primary) / 2
    multiplier <- c(restricted = 0.75, primary = 1, relaxed = 1.25)[[setting]]
    centre + c(-1, 1) * half_width * multiplier
}

ROI_SENSITIVITY_SETTINGS <- bind_rows(
    crossing(
        hypothesis_id = c('01_square', '02_golden_ratio',
                          '11_consonance', '12_equal_temperament'),
        setting = c('restricted', 'primary', 'relaxed')
    ) %>%
        mutate(
            parameter = case_when(
                hypothesis_id == '01_square' ~ 'square_tolerance',
                hypothesis_id == '02_golden_ratio' ~ 'golden_tolerance',
                TRUE ~ 'interval_tolerance'
            ),
            primary_value = case_when(
                hypothesis_id == '01_square' ~
                    UNIVERSALITY_REGIONS$shape$square_tolerance,
                hypothesis_id == '02_golden_ratio' ~
                    UNIVERSALITY_REGIONS$shape$golden_tolerance,
                TRUE ~ UNIVERSALITY_REGIONS$chord$interval_tolerance
            ),
            parameter_value = primary_value *
                c(restricted = 0.75, primary = 1, relaxed = 1.25)[setting],
            lower = NA_real_,
            upper = NA_real_
        ),
    crossing(
        hypothesis_id = '05_curve_straight',
        setting = c('restricted', 'primary', 'relaxed')
    ) %>%
        mutate(
            parameter = 'straight_threshold',
            parameter_value = c(restricted = 7.5, primary = 10,
                                relaxed = 12.5)[setting],
            lower = -parameter_value,
            upper = parameter_value
        ),
    crossing(
        hypothesis_id = c('06_s_curve', '07_c_curve'),
        setting = c('restricted', 'primary', 'relaxed')
    ) %>%
        mutate(
            parameter = 'shape_threshold',
            parameter_value = c(restricted = 31.25, primary = 25,
                                relaxed = 18.75)[setting],
            lower = NA_real_,
            upper = NA_real_
        ),
    crossing(
        hypothesis_id = c('09_blue', '10_mud_colour'),
        setting = c('restricted', 'primary', 'relaxed')
    ) %>%
        rowwise() %>%
        mutate(
            parameter = if_else(hypothesis_id == '09_blue',
                                'blue_band', 'mud_band'),
            band = list(if (hypothesis_id == '09_blue') {
                UNIVERSALITY_REGIONS$colour$blue
            } else {
                UNIVERSALITY_REGIONS$colour$mud
            }),
            bounds = list(roi_band(band, setting)),
            lower = bounds[1],
            upper = bounds[2],
            parameter_value = upper - lower
        ) %>%
        ungroup() %>%
        select(-band, -bounds),
    crossing(
        hypothesis_id = '13_small_intervals',
        setting = c('restricted', 'primary', 'relaxed')
    ) %>%
        mutate(
            parameter = 'small_interval_max',
            parameter_value = UNIVERSALITY_REGIONS$melody$small_interval_max *
                c(restricted = 0.75, primary = 1, relaxed = 1.25)[setting],
            lower = UNIVERSALITY_REGIONS$melody$minimum_interval,
            upper = parameter_value
        )
) %>%
    mutate(
        setting = factor(setting,
                         levels = c('restricted', 'primary', 'relaxed')),
        is_primary = setting == 'primary'
    ) %>%
    arrange(hypothesis_id, setting)


########################################################
# ONE-DIMENSIONAL PROJECTIONS
########################################################
shape_regions <- UNIVERSALITY_REGIONS$shape
curvature_regions <- UNIVERSALITY_REGIONS$curvature
colour_regions <- UNIVERSALITY_REGIONS$colour
chord_regions <- UNIVERSALITY_REGIONS$chord
melody_regions <- UNIVERSALITY_REGIONS$melody

HYPOTHESIS_ROIS <- bind_rows(
    tibble(
        modality = 'shape',
        component = 'Relational',
        hypothesis = c('Square', 'Golden ratio', 'Golden ratio'),
        xmin = c(
            shape_regions$square_target -
                shape_regions$square_tolerance,
            c(-shape_regions$golden_target,
              shape_regions$golden_target) -
                shape_regions$golden_tolerance
        ),
        xmax = c(
            shape_regions$square_target +
                shape_regions$square_tolerance,
            c(-shape_regions$golden_target,
              shape_regions$golden_target) +
                shape_regions$golden_tolerance
        )
    ),
    tibble(
        modality = 'curvature',
        component = 'Relational',
        hypothesis = c(
            'S-shape', 'Straight', 'C-shape', 'S-shape'
        ),
        xmin = c(-100, -10, -25, 50),
        xmax = c(-50, 10, 25, 100)
    ),
    tibble(
        modality = 'curvature',
        component = 'Absolute',
        hypothesis = c(
            'S/C-shape', 'Straight', 'S/C-shape'
        ),
        xmin = c(
            -50,
            curvature_regions$straight[1],
            curvature_regions$shape_threshold
        ),
        xmax = c(
            -curvature_regions$shape_threshold,
            curvature_regions$straight[2],
            50
        )
    ),
    tibble(
        modality = 'colour',
        component = 'Absolute',
        hypothesis = c('Mud colour', 'Blue'),
        xmin = c(
            colour_regions$mud[1],
            colour_regions$blue[1]
        ),
        xmax = c(
            colour_regions$mud[2],
            colour_regions$blue[2]
        )
    ),
    tibble(
        modality = 'chord',
        component = 'Relational',
        hypothesis = 'Consonant interval',
        xmin = chord_regions$consonant -
            chord_regions$interval_tolerance,
        xmax = chord_regions$consonant +
            chord_regions$interval_tolerance
    ),
    tibble(
        modality = 'melody',
        component = 'Relational',
        hypothesis = 'Small interval',
        xmin = c(
            -melody_regions$small_interval_max,
            melody_regions$minimum_interval
        ),
        xmax = c(
            -melody_regions$minimum_interval,
            melody_regions$small_interval_max
        )
    )
)
