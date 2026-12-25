# -----------------------------------------------------------------------------
# ThurstoneLab
# A jamovi module for Thurstonian forced-choice measurement and evidence-based
# methodological decision support on block design.
#
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
#
# This file is part of ThurstoneLab.
#
# ThurstoneLab is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License,
# or (at your option) any later version.
#
# ThurstoneLab is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
# See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with ThurstoneLab.
# If not, see https://www.gnu.org/licenses/.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Plots of the block design, the loadings and the scores.
# ES: Gráficos del diseño de bloques, las cargas y las puntuaciones.
#
# These functions receive plain data and texts already translated, and return a
# ggplot object.
# ES: Estas funciones reciben datos simples y textos ya traducidos, y devuelven
# un objeto ggplot.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .tl_map_layout()
#
# Coordinates of the block map. Blocks sit on a grid in panel order; a
# statement used once sits around its block, and one used in several blocks
# sits between them, moved away from any node it would cover. No random
# numbers, so the same design always gives the same map.
# ES: Coordenadas del mapa de bloques. Los bloques van en una cuadrícula en el
# orden del panel; una afirmación usada una vez va alrededor de su bloque, y
# una usada en varios va entre ellos, apartada de cualquier nodo que taparía.
# Sin números aleatorios: el mismo diseño da siempre el mismo mapa.
# -----------------------------------------------------------------------------
.tl_map_layout <- function(blocks, block_no) {

    n <- nrow(blocks)
    n_col <- ceiling(sqrt(n * 1.3))
    step <- 3.6
    centers <- data.frame(
        block = block_no,
        x = ((seq_len(n) - 1) %% n_col) * step,
        y = -((seq_len(n) - 1) %/% n_col) * step)

    edges <- data.frame(
        row = rep(seq_len(n), 3),
        slot = rep(1:3, each = n),
        statement = as.vector(blocks),
        stringsAsFactors = FALSE)
    times <- table(edges$statement)
    edges$shared <- as.vector(times[edges$statement]) > 1

    angle <- c(90, 210, 330) * pi / 180
    single <- edges[!edges$shared, , drop = FALSE]
    nodes <- data.frame(
        statement = single$statement,
        x = centers$x[single$row] + cos(angle[single$slot]),
        y = centers$y[single$row] + sin(angle[single$slot]),
        # Names go away from the lines: above, below, or beside when shared.
        # ES: Los nombres van lejos de las líneas: arriba, abajo, o al lado si
        # la afirmación es compartida.
        dx = 0, dy = ifelse(single$slot == 1, 0.42, -0.42), hjust = 0.5,
        stringsAsFactors = FALSE)

    for (s in unique(edges$statement[edges$shared])) {
        rows <- edges$row[edges$statement == s]
        x <- mean(centers$x[rows])
        y <- mean(centers$y[rows])
        # First free spot on a widening spiral around the midpoint.
        # ES: Primer lugar libre en una espiral creciente alrededor del punto
        # medio.
        taken <- rbind(nodes[c("x", "y")], centers[c("x", "y")])
        for (k in 0:400) {
            px <- x + 0.05 * k * cos(k * 2.4)
            py <- y + 0.05 * k * sin(k * 2.4)
            if (all((taken$x - px)^2 + (taken$y - py)^2 > 0.9^2))
                break
        }
        nodes <- rbind(nodes, data.frame(
            statement = s, x = px, y = py, dx = 0.32, dy = 0, hjust = 0,
            stringsAsFactors = FALSE))
    }

    at <- match(edges$statement, nodes$statement)
    edges$x <- centers$x[edges$row]
    edges$y <- centers$y[edges$row]
    edges$xend <- nodes$x[at]
    edges$yend <- nodes$y[at]
    list(centers = centers, nodes = nodes, edges = edges)
}

# -----------------------------------------------------------------------------
# .tl_plot_block_map()
#
# Block map (G1): squares are blocks, points are statements colored by trait,
# triangles are reverse-keyed. Dark lines join a statement to several blocks.
# It is a network, so jamovi's ggtheme is not added (it would draw axes); the
# trait colors follow jamovi's palette.
# ES: Mapa de bloques (G1): los cuadrados son bloques, los puntos son
# afirmaciones con el color de su rasgo y los triángulos son inversas. Las
# líneas oscuras unen una afirmación con varios bloques. Es una red, así que no
# se añade el ggtheme de jamovi (dibujaría ejes); los colores de los rasgos
# siguen la paleta de jamovi.
# -----------------------------------------------------------------------------
.tl_plot_block_map <- function(state, palette = NULL) {

    layout <- .tl_map_layout(state$blocks, state$block_no)
    nodes <- layout$nodes
    s <- state$statements
    at <- match(nodes$statement, s$statement)
    nodes$trait <- factor(s$trait[at], levels = state$traits)
    nodes$direction <- factor(s$direction[at], levels = c(1, -1),
                              labels = c(state$labels$positive, state$labels$reverse))
    nodes$label <- .tl_short(nodes$statement, 12)
    size <- if (nrow(state$blocks) > 12) 4 else 6

    plot <- ggplot2::ggplot() +
        ggplot2::geom_segment(
            data = layout$edges[!layout$edges$shared, , drop = FALSE],
            ggplot2::aes(x = x, y = y, xend = xend, yend = yend), colour = "grey75", linewidth = 0.6) +
        ggplot2::geom_segment(
            data = layout$edges[layout$edges$shared, , drop = FALSE],
            ggplot2::aes(x = x, y = y, xend = xend, yend = yend), colour = "grey25", linewidth = 0.9) +
        ggplot2::geom_label(
            data = layout$centers, ggplot2::aes(x = x, y = y, label = block),
            size = size * 0.62, fill = "white", colour = "grey20") +
        ggplot2::geom_point(
            data = nodes, ggplot2::aes(x = x, y = y, fill = trait, shape = direction),
            size = size, colour = "grey25") +
        ggplot2::geom_text(
            data = nodes, ggplot2::aes(x = x + dx, y = y + dy, label = label, hjust = hjust),
            size = size * 0.55, colour = "grey15") +
        ggplot2::scale_shape_manual(values = c(21, 24), drop = TRUE) +
        ggplot2::coord_equal(clip = "off") +
        ggplot2::guides(
            fill = ggplot2::guide_legend(override.aes = list(shape = 21, size = 4), order = 1),
            shape = ggplot2::guide_legend(override.aes = list(size = 4, fill = "grey80"), order = 2)) +
        ggplot2::labs(fill = state$labels$trait, shape = state$labels$direction,
                      caption = state$labels$caption) +
        ggplot2::theme_void(base_size = 13) +
        ggplot2::theme(plot.margin = ggplot2::margin(12, 12, 12, 12),
                       plot.caption = ggplot2::element_text(hjust = 0, colour = "grey30"))
    if (!is.null(palette))
        plot <- plot + ggplot2::scale_fill_manual(values = rep_len(palette, length(state$traits)),
                                                  drop = FALSE)
    plot
}

# -----------------------------------------------------------------------------
# .tl_plot_pair_matrix()
#
# Comparison matrix (G2): statements by trait on both axes; a filled cell is a
# pair compared in some block, with the number of times when it is more than
# one. Empty cells are pairs that are never compared.
# ES: Matriz de comparaciones (G2): afirmaciones por rasgo en ambos ejes; una
# celda rellena es un par comparado en algún bloque, con el número de veces si
# es más de una. Las celdas vacías son pares que nunca se comparan.
# -----------------------------------------------------------------------------
.tl_plot_pair_matrix <- function(state, ggtheme = NULL, palette = NULL) {

    s <- state$statements[order(match(state$statements$trait, state$traits)), , drop = FALSE]
    n <- nrow(s)
    a <- match(state$pairs$a, s$statement)
    b <- match(state$pairs$b, s$statement)
    cells <- data.frame(x = c(a, b), y = c(b, a), between = rep(state$pairs$between, 2))
    cells <- stats::aggregate(list(times = rep(1L, nrow(cells))), cells, sum)
    cells$kind <- factor(ifelse(cells$between, "between", "within"), levels = c("between", "within"),
                         labels = c(state$labels$between, state$labels$within))
    cuts <- cumsum(table(factor(s$trait, levels = state$traits)))
    cuts <- cuts[-length(cuts)] + 0.5
    labels <- .tl_short(s$statement, 14)
    text_size <- if (n > 30) 7 else 10

    plot <- ggplot2::ggplot(cells, ggplot2::aes(x = x, y = y)) +
        ggplot2::geom_tile(data = data.frame(x = seq_len(n), y = seq_len(n)), fill = "grey88") +
        ggplot2::geom_tile(ggplot2::aes(fill = kind), colour = "white", linewidth = 0.4) +
        ggplot2::geom_text(data = cells[cells$times > 1, , drop = FALSE],
                           ggplot2::aes(label = times), size = 3.4) +
        ggplot2::geom_vline(xintercept = cuts, colour = "grey45", linewidth = 0.4) +
        ggplot2::geom_hline(yintercept = cuts, colour = "grey45", linewidth = 0.4) +
        ggplot2::scale_x_continuous(breaks = seq_len(n), labels = labels, expand = c(0, 0),
                                    limits = c(0.5, n + 0.5)) +
        ggplot2::scale_y_reverse(breaks = seq_len(n), labels = labels, expand = c(0, 0),
                                 limits = c(n + 0.5, 0.5)) +
        ggplot2::coord_equal() +
        ggplot2::labs(x = NULL, y = NULL, fill = state$labels$comparison)
    if (!is.null(ggtheme))
        plot <- plot + ggtheme
    plot <- plot + ggplot2::theme(
        axis.text.x = ggplot2::element_text(angle = 60, hjust = 1, size = text_size),
        axis.text.y = ggplot2::element_text(size = text_size),
        legend.position = "bottom")
    if (!is.null(palette))
        plot <- plot + ggplot2::scale_fill_manual(
            values = stats::setNames(rep_len(palette, 2), levels(cells$kind)))
    plot
}

# -----------------------------------------------------------------------------
# .tl_plot_loadings()
#
# Standardized loadings with their interval, grouped by trait. Triangles are
# reverse-keyed statements, expected on the left of zero; circles are positive
# ones, expected on the right.
# ES: Cargas estandarizadas con su intervalo, agrupadas por rasgo. Los triángulos
# son afirmaciones inversas, que se esperan a la izquierda del cero; los
# círculos son positivas, que se esperan a la derecha.
# -----------------------------------------------------------------------------
.tl_plot_loadings <- function(state, ggtheme = NULL, palette = NULL) {

    d <- state$loadings
    d$trait <- factor(d$trait, levels = state$traits)
    d$row <- factor(seq_len(nrow(d)), levels = rev(seq_len(nrow(d))))
    d$direction <- factor(d$direction, levels = c(1, -1),
                          labels = c(state$labels$positive, state$labels$reverse))
    plot <- ggplot2::ggplot(d, ggplot2::aes(x = std, y = row, colour = trait)) +
        ggplot2::geom_vline(xintercept = 0, colour = "grey45", linewidth = 0.5) +
        ggplot2::geom_segment(ggplot2::aes(x = lower, xend = upper, yend = row), linewidth = 0.8) +
        ggplot2::geom_point(ggplot2::aes(shape = direction), size = 2.8) +
        ggplot2::facet_grid(trait ~ ., scales = "free_y", space = "free_y") +
        ggplot2::scale_y_discrete(labels = function(i) .tl_short(d$statement[as.integer(i)], 18)) +
        ggplot2::scale_shape_manual(values = c(16, 17), drop = TRUE) +
        ggplot2::labs(x = state$labels$x, y = NULL, shape = state$labels$direction,
                      caption = state$labels$caption)
    if (!is.null(ggtheme))
        plot <- plot + ggtheme
    plot <- plot + ggplot2::theme(
        legend.position = "bottom", plot.caption = ggplot2::element_text(hjust = 0),
        axis.text.y = ggplot2::element_text(size = 9)) +
        ggplot2::guides(colour = "none")
    if (!is.null(palette))
        plot <- plot + ggplot2::scale_colour_manual(
            values = rep_len(palette, length(state$traits)), drop = FALSE)
    plot
}

# -----------------------------------------------------------------------------
# .tl_plot_scores()
#
# Distribution of the scores of each trait. The band is one typical standard
# error to each side of the mean: how uncertain the score of one person is,
# next to how much the persons differ.
# ES: Distribución de las puntuaciones de cada rasgo. La banda es un error
# estándar típico a cada lado de la media: cuánta incertidumbre tiene la
# puntuación de una persona, junto a cuánto difieren las personas.
# -----------------------------------------------------------------------------
.tl_plot_scores <- function(state, ggtheme = NULL, palette = NULL) {

    n_traits <- length(state$traits)
    as_trait <- function(k) factor(state$traits[k], levels = state$traits)
    d <- data.frame(score = as.vector(state$score),
                    trait = as_trait(rep(seq_len(n_traits), each = nrow(state$score))))
    band <- data.frame(trait = as_trait(seq_len(n_traits)), mean = state$mean, se = state$se)
    plot <- ggplot2::ggplot(d) +
        ggplot2::geom_rect(data = band, ggplot2::aes(xmin = mean - se, xmax = mean + se,
                                                     ymin = -Inf, ymax = Inf),
                           fill = "grey70", alpha = 0.45) +
        ggplot2::geom_histogram(ggplot2::aes(x = score, fill = trait), bins = 25,
                                colour = "white", linewidth = 0.3, alpha = 0.85) +
        ggplot2::facet_wrap(~trait, ncol = min(3, n_traits)) +
        ggplot2::labs(x = state$labels$x, y = state$labels$y, caption = state$labels$caption)
    if (!is.null(ggtheme))
        plot <- plot + ggtheme
    plot <- plot + ggplot2::theme(legend.position = "none",
                                  plot.caption = ggplot2::element_text(hjust = 0))
    if (!is.null(palette))
        plot <- plot + ggplot2::scale_fill_manual(values = rep_len(palette, n_traits), drop = FALSE)
    plot
}

# Names longer than `width` are cut with an ellipsis in the plots only.
# ES: Los nombres más largos que `width` se cortan con puntos suspensivos solo
# en los gráficos.
.tl_short <- function(x, width) {
    long <- nchar(x) > width
    x[long] <- paste0(substr(x[long], 1, width - 1), "\u2026")
    x
}
