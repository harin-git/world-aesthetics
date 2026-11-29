#' Supplementary figure illustrating the stimulus spaces.
#'
#' Method: For each modality, take a 5 x 5 grid of evenly spaced parameter
#' combinations, number them on a small coordinate map (left) and draw the
#' corresponding stimuli in the same grid positions (right). Visual stimuli are
#' drawn as presented (100 x 100 frame); auditory stimuli are drawn as piano
#' rolls (pitch against time) because they cannot be shown directly.
#'
#' Inputs:  none (stimulus definitions follow Methods, Stimuli and procedure)
#' Outputs: figures/02_taste_space/stimulus_space_examples.png

source('analysis/util/setup.R')

GRID <- list(
    shape     = list(x = seq(20, 60, length.out = 5),   lim = c(20, 60),
                     xlab = 'Width (px)', ylab = 'Height (px)'),
    curvature = list(x = seq(-50, 50, length.out = 5),  lim = c(-50, 50),
                     xlab = 'Top control point, a', ylab = 'Bottom control point, b'),
    colour    = list(x = seq(0, 288, length.out = 5),   lim = c(0, 360),
                     xlab = 'Hue, left (°)', ylab = 'Hue, right (°)'),
    chord     = list(x = seq(60, 75, length.out = 5),   lim = c(60, 75),
                     xlab = 'Note 1 (MIDI)', ylab = 'Note 2 (MIDI)'),
    melody    = list(x = seq(60, 75, length.out = 5),   lim = c(60, 75),
                     xlab = 'Note 1 (MIDI)', ylab = 'Note 2 (MIDI)')
)

# Points numbered in reading order, so map position and stimulus position match:
# column = parameter 1 (left to right), row = parameter 2 (top = highest).
grid_points <- function(m) {
    v <- GRID[[m]]$x
    expand_grid(row = 1:5, col = 1:5) %>%
        mutate(id = (row - 1) * 5 + col, p1 = v[col], p2 = v[6 - row])
}

map_panel <- function(m) {
    g <- GRID[[m]]
    pad <- diff(g$lim) * 0.08
    brk <- switch(m, shape = c(20, 40, 60), curvature = c(-50, 0, 50),
                  colour = c(0, 180, 360), c(60, 65, 70, 75))
    ggplot(grid_points(m), aes(p1, p2)) +
        geom_text(aes(label = id), size = 1.7) +
        scale_x_continuous(limits = g$lim + c(-pad, pad), breaks = brk) +
        scale_y_continuous(limits = g$lim + c(-pad, pad), breaks = brk) +
        labs(x = g$xlab, y = g$ylab) +
        theme(aspect.ratio = 1,
              axis.title = element_text(size = 6), axis.text = element_text(size = 5.5))
}

# Each stimulus occupies a unit cell; s in [0, 1] maps the 100 x 100 frame.
CELL <- 0.86
cell_xy <- function(col, row, sx, sy) {
    tibble(x = col - 0.5 - CELL / 2 + CELL * sx, y = (6 - row) - 0.5 - CELL / 2 + CELL * sy)
}

stimulus_layers <- function(m, pts) {
    if (m == 'shape') {
        rects <- pts %>% mutate(
            xmin = col - 0.5 - CELL / 2 + CELL * (50 - p1 / 2) / 100,
            xmax = col - 0.5 - CELL / 2 + CELL * (50 + p1 / 2) / 100,
            ymin = (6 - row) - 0.5 - CELL / 2 + CELL * (50 - p2 / 2) / 100,
            ymax = (6 - row) - 0.5 - CELL / 2 + CELL * (50 + p2 / 2) / 100)
        return(list(geom_rect(data = rects, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                              fill = 'black', inherit.aes = FALSE)))
    }
    if (m == 'curvature') {
        t <- seq(0, 1, length.out = 60)
        curves <- pts %>% rowwise() %>% reframe({
            # Cubic Bezier from (50,0) to (50,100) with controls (50+a,25), (50+b,75);
            # y runs downwards on screen, so the top control point is at y = 25.
            bx <- (1 - t)^3 * 50 + 3 * (1 - t)^2 * t * (50 + p1) + 3 * (1 - t) * t^2 * (50 + p2) + t^3 * 50
            by <- (1 - t)^3 * 0 + 3 * (1 - t)^2 * t * 25 + 3 * (1 - t) * t^2 * 75 + t^3 * 100
            bind_cols(id = id, cell_xy(col, row, bx / 100, 1 - by / 100))
        })
        return(list(geom_path(data = curves, aes(x, y, group = id), linewidth = 0.35,
                              lineend = 'round', inherit.aes = FALSE)))
    }
    if (m == 'colour') {
        hex <- function(h) farver::encode_colour(cbind(0.7, 0.15, h), from = 'oklch')
        halves <- bind_rows(
            pts %>% mutate(xmin = col - 0.5 - CELL / 2, xmax = col - 0.5, fill = hex(p1)),
            pts %>% mutate(xmin = col - 0.5, xmax = col - 0.5 + CELL / 2, fill = hex(p2))
        ) %>% mutate(ymin = (6 - row) - 0.5 - CELL / 2, ymax = (6 - row) - 0.5 + CELL / 2)
        return(list(geom_rect(data = halves, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
                                                 fill = fill), inherit.aes = FALSE),
                    scale_fill_identity()))
    }
    # Auditory: piano roll, pitch 60-75 mapped below the number label on the vertical axis, time on the
    # horizontal. Chords: both notes for the whole 1 s. Melodies: 0.75 s, 0.5 s
    # silence, 0.75 s, so the two notes occupy the outer 37.5% of the cell.
    span <- if (m == 'chord') list(c(0.06, 0.94), c(0.06, 0.94)) else list(c(0.06, 0.39), c(0.61, 0.94))
    yy <- function(p) 0.1 + 0.58 * (p - 60) / 15  # leaves the top strip for the number
    notes <- bind_rows(
        pts %>% mutate(note = 1, p = p1, s0 = span[[1]][1], s1 = span[[1]][2]),
        pts %>% mutate(note = 2, p = p2, s0 = span[[2]][1], s1 = span[[2]][2])
    ) %>% mutate(
        xmin = col - 0.5 - CELL / 2 + CELL * s0, xmax = col - 0.5 - CELL / 2 + CELL * s1,
        ymin = (6 - row) - 0.5 - CELL / 2 + CELL * (yy(p) - 0.025),
        ymax = (6 - row) - 0.5 - CELL / 2 + CELL * (yy(p) + 0.025))
    list(geom_rect(data = notes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                   fill = 'black', inherit.aes = FALSE))
}

stimulus_panel <- function(m) {
    pts <- grid_points(m)
    frames <- pts %>% mutate(xmin = col - 0.5 - CELL / 2, xmax = col - 0.5 + CELL / 2,
                             ymin = (6 - row) - 0.5 - CELL / 2, ymax = (6 - row) - 0.5 + CELL / 2)
    ggplot() +
        geom_rect(data = frames, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                  fill = 'white', colour = 'grey75', linewidth = 0.2) +
        stimulus_layers(m, pts) +
        geom_text(data = frames, aes(xmin + 0.02, ymax - 0.02, label = id), size = 1.3,
                  hjust = 0, vjust = 1, colour = 'grey35') +
        coord_fixed(xlim = c(0, 5), ylim = c(0, 5), expand = FALSE) +
        theme_void()
}

# Title centred over the map and the stimulus grid together.
title_strip <- function(m) {
    ggplot() + annotate('text', x = 0.5, y = 0.5, label = str_to_title(m),
                        size = 8 / .pt, fontface = 'bold') +
        coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) + theme_void()
}
blocks <- map2(names(GRID), letters[1:5], \(m, tag)
    wrap_elements(full = title_strip(m) / (map_panel(m) + stimulus_panel(m)) +
                      plot_layout(heights = c(0.09, 1))) +
        labs(tag = tag))
# Rows of two, two and one (centred).
p <- (blocks[[1]] + blocks[[2]]) /
    (blocks[[3]] + blocks[[4]]) /
    (plot_spacer() + blocks[[5]] + plot_spacer() + plot_layout(widths = c(0.5, 1, 0.5)))
save_plot('02_taste_space/stimulus_space_examples', plot = p, size = 'full', height = 140)
