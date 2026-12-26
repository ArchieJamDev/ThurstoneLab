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
# Plots of the block design, the choices, the model and the scores.
# ES: Gráficos del diseño de bloques, las elecciones, el modelo y las
# puntuaciones.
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
    size <- ncol(blocks)
    n_col <- ceiling(sqrt(n * 1.3))
    step <- 3.6
    centers <- data.frame(
        block = block_no,
        x = ((seq_len(n) - 1) %% n_col) * step,
        y = -((seq_len(n) - 1) %/% n_col) * step)

    edges <- data.frame(
        row = rep(seq_len(n), size),
        slot = rep(seq_len(size), each = n),
        statement = as.vector(blocks),
        stringsAsFactors = FALSE)
    times <- table(edges$statement)
    edges$shared <- as.vector(times[edges$statement]) > 1

    angle <- switch(as.character(size), "2" = c(90, 270), "3" = c(90, 210, 330),
                    "4" = c(135, 45, 225, 315)) * pi / 180
    single <- edges[!edges$shared, , drop = FALSE]
    nodes <- data.frame(
        statement = single$statement,
        x = centers$x[single$row] + cos(angle[single$slot]),
        y = centers$y[single$row] + sin(angle[single$slot]),
        # Names go away from the lines: above, below, or beside when shared.
        # ES: Los nombres van lejos de las líneas: arriba, abajo, o al lado si
        # la afirmación es compartida.
        dx = 0, dy = ifelse(sin(angle[single$slot]) > 0, 0.42, -0.42), hjust = 0.5,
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
        ggplot2::labs(fill = state$labels$trait, shape = state$labels$direction) +
        ggplot2::theme_void(base_size = 13) +
        ggplot2::theme(plot.margin = ggplot2::margin(12, 12, 12, 12))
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
        axis.text.x = ggplot2::element_text(angle = 60, hjust = 1, vjust = 1,
                                             size = text_size),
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
        ggplot2::labs(x = state$labels$x, y = NULL, shape = state$labels$direction)
    if (!is.null(ggtheme))
        plot <- plot + ggtheme
    plot <- plot + ggplot2::theme(
        legend.position = "bottom", axis.text.y = .tl_names()) +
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
        ggplot2::labs(x = state$labels$x, y = state$labels$y)
    if (!is.null(ggtheme))
        plot <- plot + ggtheme
    plot <- plot + ggplot2::theme(legend.position = "none",
                                  panel.spacing.x = ggplot2::unit(1.4, "lines"))
    if (!is.null(palette))
        plot <- plot + ggplot2::scale_fill_manual(values = rep_len(palette, n_traits), drop = FALSE)
    plot
}

# The names of an axis, apart from its marks.
# ES: Los nombres de un eje, separados de sus marcas.
.tl_names <- function() ggplot2::element_text(size = 10, margin = ggplot2::margin(r = 4))

# Legend below, and jamovi's theme if there is one. The own adjustments go after
# ggtheme, which would undo them.
# ES: Leyenda abajo y el tema de jamovi si lo hay. Los ajustes propios van después
# de ggtheme, que los desharía.
.tl_finish <- function(plot, ggtheme, ...) {
    if (!is.null(ggtheme))
        plot <- plot + ggtheme
    plot + ggplot2::theme(legend.position = "bottom", ...)
}

# Two colors that also differ without a palette.
# ES: Dos colores que también se distinguen sin paleta.
.tl_two <- function(palette) if (is.null(palette)) c("grey35", "grey70") else rep_len(palette, 2)

# -----------------------------------------------------------------------------
# .tl_plot_choices()
#
# Proportion that prefers the first statement of each comparison (G3), from the
# largest to the smallest. Bars start at .50, where nobody wins: a long bar to
# either side is a one-sided comparison.
# ES: Proporción que prefiere la primera afirmación de cada comparación (G3), de
# mayor a menor. Las barras parten de 0,50, donde nadie gana: una barra larga
# hacia cualquier lado es una comparación desequilibrada.
# -----------------------------------------------------------------------------
.tl_plot_choices <- function(state, ggtheme = NULL, palette = NULL) {
    d <- state$choices
    name <- function(x) .tl_short(x, 14)
    d$label <- sprintf("%d: %s > %s", d$block, name(d$a), name(d$b))
    d$row <- factor(seq_len(nrow(d)), levels = order(d$p))
    d$kind <- factor(ifelse(d$extreme, "extreme", "fine"), levels = c("fine", "extreme"),
                     labels = c(state$labels$fine, state$labels$extreme))
    plot <- ggplot2::ggplot(d, ggplot2::aes(y = row)) +
        ggplot2::geom_segment(ggplot2::aes(x = 0.5, xend = p, yend = row, colour = kind),
                              linewidth = 4) +
        ggplot2::geom_vline(xintercept = 0.5, colour = "grey30", linewidth = 0.5) +
        ggplot2::geom_vline(xintercept = c(0.05, 0.95), colour = "grey45", linetype = "dashed",
                            linewidth = 0.4) +
        ggplot2::scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
        ggplot2::scale_y_discrete(labels = function(i) d$label[as.integer(i)]) +
        ggplot2::labs(x = state$labels$x, y = NULL, colour = NULL)
    .tl_finish(plot, ggtheme, axis.text.y = .tl_names()) +
        ggplot2::scale_colour_manual(values = stats::setNames(.tl_two(palette), levels(d$kind)),
                                     drop = TRUE)
}

# -----------------------------------------------------------------------------
# .tl_plot_desirability()
#
# Declared desirability of the statements of each block (G15), over a band as
# wide as the range of the block. Each statement has its own row, the most
# desirable first, so that equal values do not hide each other.
# ES: Deseabilidad declarada de las afirmaciones de cada bloque (G15), sobre una
# banda tan ancha como la amplitud del bloque. Cada afirmación tiene su propia
# fila, la más deseable primero, para que los valores iguales no se tapen.
# -----------------------------------------------------------------------------
.tl_plot_desirability <- function(state, ggtheme = NULL, palette = NULL) {
    d <- state$points
    d <- d[order(d$block, -d$value), ]
    blocks <- unique(d$block)
    d$trait <- factor(d$trait, levels = state$traits)
    size <- stats::ave(d$value, d$block, FUN = length)
    place <- stats::ave(d$value, d$block, FUN = seq_along)
    d$row <- match(d$block, blocks) + 0.8 * (place - (size + 1) / 2) / size
    d$label <- .tl_short(d$statement, 28)
    band <- do.call(rbind, lapply(split(d, d$block), function(x) data.frame(
        row = match(x$block[1], blocks), from = min(x$value), to = max(x$value),
        wide = x$block[1] %in% state$wide)))
    plot <- ggplot2::ggplot(d) +
        ggplot2::geom_hline(yintercept = seq_along(blocks)[-1] - 0.5, colour = "grey92") +
        ggplot2::geom_rect(data = band, ggplot2::aes(xmin = from, xmax = to, ymin = row - 0.4,
                                                     ymax = row + 0.4),
                           fill = ifelse(band$wide, "grey72", "grey92")) +
        ggplot2::geom_point(ggplot2::aes(x = value, y = row, fill = trait), shape = 21,
                            size = 3.2, colour = "white") +
        ggplot2::geom_text(ggplot2::aes(x = value, y = row, label = paste0("  ", label)),
                           hjust = 0, size = 3.4, colour = "grey15") +
        # Room at the right for the longest name.
        # ES: Espacio a la derecha para el nombre más largo.
        ggplot2::scale_x_continuous(n.breaks = 8, expand = ggplot2::expansion(
            mult = c(0.05, 0.05 + 0.014 * max(nchar(d$label))))) +
        ggplot2::scale_y_reverse(breaks = seq_along(blocks), labels = blocks,
                                 expand = ggplot2::expansion(add = 0.1)) +
        ggplot2::labs(x = state$labels$x, y = state$labels$y, fill = state$labels$trait)
    plot <- .tl_finish(plot, ggtheme)
    if (!is.null(palette))
        plot <- plot + ggplot2::scale_fill_manual(
            values = rep_len(palette, length(state$traits)), drop = FALSE)
    plot
}

# -----------------------------------------------------------------------------
# .tl_plot_correlations()
#
# Trait correlations of the model (G8). The intervals are in the table.
# ES: Correlaciones entre rasgos del modelo (G8). Los intervalos están en la
# tabla.
# -----------------------------------------------------------------------------
.tl_plot_correlations <- function(state, ggtheme = NULL, palette = NULL) {
    n <- length(state$traits)
    a <- match(state$r$first, state$traits)
    b <- match(state$r$second, state$traits)
    d <- data.frame(x = c(a, b, seq_len(n)), y = c(b, a, seq_len(n)),
                    r = c(state$r$r, state$r$r, rep(NA, n)))
    labels <- .tl_short(state$traits, 16)
    level <- n <= 5 && max(nchar(labels)) <= 10
    colors <- .tl_two(palette)
    plot <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y)) +
        ggplot2::geom_tile(ggplot2::aes(fill = r), colour = "white", linewidth = 0.8) +
        ggplot2::geom_text(ggplot2::aes(label = ifelse(is.na(r), "", sprintf("%.2f", r))), size = 4.5) +
        ggplot2::scale_x_continuous(breaks = seq_len(n), labels = labels, expand = c(0, 0)) +
        ggplot2::scale_y_reverse(breaks = seq_len(n), labels = labels, expand = c(0, 0)) +
        ggplot2::coord_equal() +
        ggplot2::labs(x = NULL, y = NULL, fill = state$labels$fill)
    .tl_finish(plot, ggtheme,
               axis.text.x = if (level) ggplot2::element_text(angle = 0, hjust = 0.5)
                   else ggplot2::element_text(angle = 40, hjust = 1, vjust = 1)) +
        ggplot2::theme(legend.position = "right") +
        ggplot2::scale_fill_gradient2(low = colors[2], mid = "white", high = colors[1], midpoint = 0,
                                      limits = c(-1, 1), na.value = "grey85")
}

# -----------------------------------------------------------------------------
# .tl_plot_utilities()
#
# Mean utilities with their interval (G4), one panel per scale: statements of
# different panels are not comparable.
# ES: Utilidades medias con su intervalo (G4), un panel por escala: las
# afirmaciones de paneles distintos no se pueden comparar.
# -----------------------------------------------------------------------------
.tl_plot_utilities <- function(state, ggtheme = NULL, palette = NULL) {
    d <- state$utilities
    d$trait <- factor(d$trait, levels = state$traits)
    d$row <- factor(seq_len(nrow(d)), levels = rev(seq_len(nrow(d))))
    plot <- ggplot2::ggplot(d, ggplot2::aes(x = mean, y = row, colour = trait)) +
        ggplot2::geom_vline(xintercept = 0, colour = "grey45", linewidth = 0.5) +
        ggplot2::geom_segment(data = d[!is.na(d$lower), , drop = FALSE],
                              ggplot2::aes(x = lower, xend = upper, yend = row), linewidth = 0.8) +
        ggplot2::geom_point(ggplot2::aes(shape = reference), size = 2.8) +
        ggplot2::scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), guide = "none") +
        ggplot2::scale_y_discrete(labels = function(i) .tl_short(d$statement[as.integer(i)], 18)) +
        ggplot2::labs(x = state$labels$x, y = NULL, colour = state$labels$trait)
    if (nlevels(d$scale) > 1)
        plot <- plot + ggplot2::facet_grid(scale ~ ., scales = "free_y", space = "free_y")
    plot <- .tl_finish(plot, ggtheme, axis.text.y = .tl_names(),
                       strip.text.y = ggplot2::element_text(angle = 0, size = 10))
    if (!is.null(palette))
        plot <- plot + ggplot2::scale_colour_manual(
            values = rep_len(palette, length(state$traits)), drop = FALSE)
    plot
}

# -----------------------------------------------------------------------------
# .tl_plot_residuals()
#
# Observed and expected correlations of every pair of comparisons (G10). The
# worst ones, off by more than .10, carry their name.
# ES: Correlaciones observadas y esperadas de cada par de comparaciones (G10).
# Las peores, con más de 0,10 de diferencia, llevan su nombre.
# -----------------------------------------------------------------------------
.tl_plot_residuals <- function(state, ggtheme = NULL, palette = NULL) {
    d <- data.frame(expected = state$expected, observed = state$observed)
    colors <- .tl_two(palette)
    limit <- range(d)
    plot <- ggplot2::ggplot(d, ggplot2::aes(x = expected, y = observed)) +
        ggplot2::geom_abline(slope = 1, intercept = 0, colour = "grey40", linewidth = 0.5) +
        ggplot2::geom_point(alpha = 0.5, size = 1.6, colour = colors[1]) +
        ggplot2::coord_equal(xlim = limit, ylim = limit, clip = "off") +
        ggplot2::labs(x = state$labels$x, y = state$labels$y)
    if (nrow(state$worst) > 0) {
        worst <- .tl_place_names(state$worst, limit)
        plot <- plot +
            ggplot2::geom_segment(data = worst, ggplot2::aes(x = x, y = y, xend = at, yend = row),
                                  colour = "grey55", linewidth = 0.4) +
            ggplot2::geom_point(data = worst, ggplot2::aes(x = x, y = y), size = 2.4,
                                colour = colors[2]) +
            ggplot2::geom_label(data = worst,
                                ggplot2::aes(x = at, y = row, label = label, hjust = hjust),
                                size = 3.4, colour = "grey20", fill = "white", linewidth = 0)
    }
    .tl_finish(plot, ggtheme)
}

# -----------------------------------------------------------------------------
# .tl_place_names()
#
# Places of the names of the worst points: `at`, `row` and `hjust`. The points follow
# the diagonal, so a name goes to the free side: right of a point below the diagonal,
# left of one above it. Names that would touch, or that do not fit beside their point,
# move away from the diagonal.
# ES: Lugar de los nombres de los peores puntos: `at`, `row` y `hjust`. Los puntos
# siguen la diagonal, así que un nombre va al lado libre: a la derecha de un punto que
# está debajo de la diagonal, a la izquierda de uno que está encima. Los nombres que se
# tocarían, o que no caben junto a su punto, se apartan de la diagonal.
# -----------------------------------------------------------------------------
.tl_place_names <- function(worst, limit) {
    side <- ifelse(worst$y > worst$x, 1, -1)
    span <- diff(limit)
    worst$at <- worst$x - side * 0.03 * span
    worst$hjust <- ifelse(side > 0, 1, 0)
    worst$row <- worst$y
    end <- worst$at - side * 0.0125 * span * nchar(worst$label)
    # The right margin is free, so a name can pass that edge a little.
    # ES: El margen derecho está libre: un nombre puede pasar un poco de ese borde.
    out <- end > limit[2] + 0.15 * span | end < limit[1]
    worst$at[out] <- ifelse(side[out] > 0, limit[1], limit[2])
    worst$hjust[out] <- 1 - worst$hjust[out]
    worst$row[out] <- worst$y[out] + side[out] * 0.07 * span
    for (s in unique(side)) {
        rows <- which(side == s)
        rows <- rows[order(s * worst$row[rows])]
        for (k in seq_along(rows)[-1])
            worst$row[rows[k]] <- s * max(s * worst$row[rows[k]],
                                          s * worst$row[rows[k - 1]] + 0.06 * span)
    }
    worst
}

# -----------------------------------------------------------------------------
# .tl_plot_block_residuals()
#
# Root mean square residual of each block (G11), from the worst to the best.
# ES: Raíz de la media cuadrática de los residuos de cada bloque (G11), del peor
# al mejor.
# -----------------------------------------------------------------------------
.tl_plot_block_residuals <- function(state, ggtheme = NULL, palette = NULL) {
    d <- state$blocks
    d$row <- factor(d$block, levels = d$block[order(d$rms)])
    plot <- ggplot2::ggplot(d, ggplot2::aes(x = rms, y = row)) +
        ggplot2::geom_col(fill = .tl_two(palette)[1], width = 0.7) +
        ggplot2::geom_vline(xintercept = 0.10, colour = "grey40", linetype = "dashed",
                            linewidth = 0.5) +
        ggplot2::labs(x = state$labels$x, y = state$labels$y)
    .tl_finish(plot, ggtheme)
}

# -----------------------------------------------------------------------------
# .tl_plot_precision()
#
# Reliability of each trait, with its typical standard error written (G12).
# ES: Fiabilidad de cada rasgo, con su error estándar típico escrito (G12).
# -----------------------------------------------------------------------------
.tl_plot_precision <- function(state, ggtheme = NULL, palette = NULL) {
    n <- length(state$traits)
    d <- data.frame(trait = factor(state$traits, levels = rev(state$traits)),
                    reliability = state$reliability, label = sprintf(state$labels$se, state$se))
    plot <- ggplot2::ggplot(d, ggplot2::aes(x = reliability, y = trait)) +
        ggplot2::geom_col(ggplot2::aes(fill = trait), width = 0.65) +
        ggplot2::geom_text(ggplot2::aes(x = 0.02, label = label), hjust = 0, size = 3.8) +
        ggplot2::geom_vline(xintercept = 0.70, colour = "grey30", linetype = "dashed",
                            linewidth = 0.5) +
        ggplot2::scale_x_continuous(limits = c(0, 1), expand = c(0, 0, 0.03, 0)) +
        ggplot2::labs(x = state$labels$x, y = NULL)
    plot <- .tl_finish(plot, ggtheme) + ggplot2::theme(legend.position = "none")
    if (!is.null(palette))
        plot <- plot + ggplot2::scale_fill_manual(values = rev(rep_len(palette, n)), drop = FALSE)
    plot
}

# -----------------------------------------------------------------------------
# .tl_plot_curve()
#
# Standard error of the scores along each trait (G13). The lines also differ in
# their stroke, not only in color. Dashed line: the error of a reliability of .70.
# ES: Error estándar de las puntuaciones a lo largo de cada rasgo (G13). Las líneas
# también se distinguen por su trazo, no solo por el color. Línea discontinua: el
# error de una fiabilidad de 0,70.
# -----------------------------------------------------------------------------
.tl_plot_curve <- function(state, ggtheme = NULL, palette = NULL) {
    d <- state$curve
    d$trait <- factor(d$trait, levels = state$traits)
    strokes <- c("solid", "longdash", "dotdash", "twodash", "dotted")
    plot <- ggplot2::ggplot(d, ggplot2::aes(x = level, y = se, colour = trait, linetype = trait)) +
        ggplot2::geom_hline(yintercept = sqrt(0.30), colour = "grey40", linetype = "dashed",
                            linewidth = 0.5) +
        ggplot2::geom_line(linewidth = 1.1) +
        ggplot2::scale_y_continuous(limits = c(0, max(0.75, d$se))) +
        ggplot2::scale_linetype_manual(values = rep_len(strokes, length(state$traits)),
                                       drop = FALSE) +
        ggplot2::labs(x = state$labels$x, y = state$labels$y, colour = state$labels$trait,
                      linetype = state$labels$trait)
    plot <- .tl_finish(plot, ggtheme, legend.key.width = ggplot2::unit(2.2, "lines"))
    if (!is.null(palette))
        plot <- plot + ggplot2::scale_colour_manual(
            values = rep_len(palette, length(state$traits)), drop = FALSE)
    plot
}

# -----------------------------------------------------------------------------
# .tl_plot_impact()
#
# Difference in the mean of each trait between each group and the reference, with
# its interval.
# ES: Diferencia en la media de cada rasgo entre cada grupo y la referencia, con su
# intervalo.
# -----------------------------------------------------------------------------
.tl_plot_impact <- function(state, ggtheme = NULL, palette = NULL) {
    d <- state$impact
    d$trait <- factor(d$trait, levels = rev(state$traits))
    d$pair <- factor(d$pair, levels = unique(d$pair))
    plot <- ggplot2::ggplot(d, ggplot2::aes(x = difference, y = trait)) +
        ggplot2::geom_vline(xintercept = 0, colour = "grey45", linewidth = 0.5) +
        ggplot2::geom_segment(ggplot2::aes(x = lower, xend = upper, yend = trait),
                              linewidth = 1, colour = .tl_two(palette)[1]) +
        ggplot2::geom_point(size = 3.2, colour = .tl_two(palette)[1]) +
        ggplot2::facet_grid(pair ~ .) +
        ggplot2::expand_limits(x = c(-0.5, 0.5)) +
        ggplot2::labs(x = state$labels$x, y = NULL)
    if (nlevels(d$pair) == 1)
        plot <- plot + ggplot2::facet_null()
    .tl_finish(plot, ggtheme)
}

# -----------------------------------------------------------------------------
# .tl_plot_dif()
#
# Change in the probability of preferring the first statement of each comparison,
# for persons with the same traits. The blocks that work differently have another
# color and another shape.
# ES: Cambio en la probabilidad de preferir la primera afirmación de cada
# comparación, en personas con los mismos rasgos. Los bloques que funcionan
# distinto tienen otro color y otra forma.
# -----------------------------------------------------------------------------
.tl_plot_dif <- function(state, ggtheme = NULL, palette = NULL) {
    d <- state$size
    name <- function(x) .tl_short(x, 14)
    label <- sprintf("%d: %s > %s", d$block, name(d$first), name(d$second))
    d$row <- factor(label, levels = rev(unique(label)))
    d$pair <- factor(d$pair, levels = unique(d$pair))
    kind <- c(state$labels$fine, state$labels$flagged)
    d$kind <- factor(ifelse(d$flagged, kind[2], kind[1]), levels = kind)
    colors <- if (is.null(palette)) c("grey35", "grey35") else rep_len(palette, 2)
    plot <- ggplot2::ggplot(d, ggplot2::aes(y = row, colour = kind)) +
        ggplot2::geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.5) +
        ggplot2::geom_segment(ggplot2::aes(x = 0, xend = difference, yend = row), linewidth = 0.7) +
        ggplot2::geom_point(ggplot2::aes(x = difference, shape = kind), size = 2.8) +
        ggplot2::scale_shape_manual(values = stats::setNames(c(16, 17), kind), drop = TRUE) +
        ggplot2::scale_colour_manual(values = stats::setNames(colors, kind), drop = TRUE) +
        ggplot2::expand_limits(x = c(-0.2, 0.2)) +
        ggplot2::labs(x = state$labels$x, y = NULL, colour = NULL, shape = NULL)
    if (nlevels(d$pair) > 1)
        plot <- plot + ggplot2::facet_wrap(~pair, ncol = min(3, nlevels(d$pair)))
    .tl_finish(plot, ggtheme, axis.text.y = .tl_names())
}

# -----------------------------------------------------------------------------
# .tl_plot_classical()
#
# Classical score against the Thurstonian score of each person (G7), with their
# correlation. Persons with the same classical score spread vertically: the
# model tells them apart.
# ES: Puntuación clásica frente a la thurstoniana de cada persona (G7), con su
# correlación. Las personas con la misma puntuación clásica se separan en
# vertical: el modelo las distingue.
# -----------------------------------------------------------------------------
.tl_plot_classical <- function(state, ggtheme = NULL, palette = NULL) {
    n_traits <- length(state$traits)
    r <- vapply(seq_len(n_traits), function(k) suppressWarnings(stats::cor(
        state$classical[, k], state$score[, k], use = "complete.obs")), numeric(1))
    strip <- sprintf("%s (r = %.2f)", state$traits, r)
    d <- data.frame(classical = as.vector(state$classical), score = as.vector(state$score),
                    trait = factor(rep(strip, each = nrow(state$score)), levels = strip))
    d <- d[stats::complete.cases(d), ]
    plot <- ggplot2::ggplot(d, ggplot2::aes(x = classical, y = score, colour = trait)) +
        ggplot2::geom_point(alpha = 0.35, size = 1.3) +
        ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "grey25",
                             linewidth = 0.6) +
        ggplot2::facet_wrap(~trait, ncol = min(3, n_traits)) +
        ggplot2::labs(x = state$labels$x, y = state$labels$y)
    plot <- .tl_finish(plot, ggtheme, panel.spacing.x = ggplot2::unit(1.4, "lines")) +
        ggplot2::theme(legend.position = "none")
    if (!is.null(palette))
        plot <- plot + ggplot2::scale_colour_manual(values = rep_len(palette, n_traits),
                                                    drop = FALSE)
    plot
}

# -----------------------------------------------------------------------------
# .tl_plot_contrast()
#
# Correlations between traits with classical scoring and in the model (G9).
# ES: Correlaciones entre rasgos con la puntuación clásica y en el modelo (G9).
# -----------------------------------------------------------------------------
.tl_plot_contrast <- function(state, ggtheme = NULL, palette = NULL) {
    n <- length(state$pair)
    pair <- factor(state$pair, levels = rev(state$pair))
    kind <- c(state$labels$classical, state$labels$model)
    d <- data.frame(pair = rep(pair, 2), r = c(state$classical, state$model),
                    kind = factor(rep(kind, each = n), levels = kind))
    plot <- ggplot2::ggplot(d, ggplot2::aes(x = r, y = pair, fill = kind)) +
        ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.7) +
        ggplot2::geom_vline(xintercept = 0, colour = "grey30", linewidth = 0.5) +
        ggplot2::scale_x_continuous(limits = c(-1, 1)) +
        ggplot2::labs(x = state$labels$x, y = NULL, fill = NULL)
    .tl_finish(plot, ggtheme) +
        ggplot2::scale_fill_manual(values = stats::setNames(rev(.tl_two(palette)), kind))
}

# -----------------------------------------------------------------------------
# .tl_plot_profile()
#
# Scores of one person with their 95% interval over the distribution of the
# sample (G14).
# ES: Puntuaciones de una persona con su intervalo del 95 % sobre la distribución
# de la muestra (G14).
# -----------------------------------------------------------------------------
.tl_plot_profile <- function(state, ggtheme = NULL, palette = NULL) {
    d <- data.frame(trait = factor(state$traits, levels = rev(state$traits)), score = state$score,
                    from = state$score - 1.96 * state$se, to = state$score + 1.96 * state$se,
                    q05 = state$group[1, ], q25 = state$group[2, ], q50 = state$group[3, ],
                    q75 = state$group[4, ], q95 = state$group[5, ])
    plot <- ggplot2::ggplot(d, ggplot2::aes(y = trait, yend = trait)) +
        ggplot2::geom_segment(ggplot2::aes(x = q05, xend = q95), linewidth = 9, colour = "grey90") +
        ggplot2::geom_segment(ggplot2::aes(x = q25, xend = q75), linewidth = 9, colour = "grey78") +
        ggplot2::geom_point(ggplot2::aes(x = q50), shape = "|", size = 7, colour = "white") +
        ggplot2::geom_segment(ggplot2::aes(x = from, xend = to), linewidth = 1,
                              colour = "grey15") +
        ggplot2::geom_point(ggplot2::aes(x = score), size = 4, shape = 21, colour = "grey15",
                            fill = .tl_two(palette)[1]) +
        ggplot2::labs(title = state$labels$title, x = state$labels$x, y = NULL)
    .tl_finish(plot, ggtheme)
}

# Names longer than `width` are cut with an ellipsis in the plots only.
# ES: Los nombres más largos que `width` se cortan con puntos suspensivos solo
# en los gráficos.
.tl_short <- function(x, width) {
    long <- nchar(x) > width
    x[long] <- paste0(substr(x[long], 1, width - 1), "\u2026")
    x
}

# -----------------------------------------------------------------------------
# .tl_plot_recovery()
#
# Assumed against estimated loadings of the simulated samples (G16). The bar holds
# 95% of the estimates of each statement; on the diagonal, the design recovers what
# was assumed.
# ES: Cargas supuestas frente a las estimadas en las muestras simuladas (G16). La
# barra contiene el 95 % de las estimaciones de cada afirmación; sobre la diagonal, el
# diseño recupera lo supuesto.
# -----------------------------------------------------------------------------
.tl_plot_recovery <- function(state, ggtheme = NULL, palette = NULL) {
    d <- state$statement
    d$trait <- factor(d$trait, levels = state$traits)
    plot <- ggplot2::ggplot(d, ggplot2::aes(x = true, y = mean, colour = trait, shape = trait)) +
        ggplot2::geom_abline(slope = 1, intercept = 0, colour = "grey40", linetype = "dashed") +
        ggplot2::geom_linerange(ggplot2::aes(ymin = lower, ymax = upper), linewidth = 0.6,
                                alpha = 0.7) +
        ggplot2::geom_point(size = 2.6) +
        ggplot2::scale_shape_manual(values = rep_len(c(16, 17, 15, 18, 8, 3, 4),
                                                     length(state$traits)), drop = FALSE) +
        ggplot2::labs(x = state$labels$x, y = state$labels$y, colour = state$labels$trait,
                      shape = state$labels$trait)
    plot <- .tl_finish(plot, ggtheme)
    if (!is.null(palette))
        plot <- plot + ggplot2::scale_colour_manual(
            values = rep_len(palette, length(state$traits)), drop = FALSE)
    plot
}

# -----------------------------------------------------------------------------
# .tl_plot_sizes()
#
# What more persons change and what they do not (G17): the error of the estimates and
# the reliability of the scores by sample size, each with the target of the user.
# ES: Qué cambian más personas y qué no (G17): el error de las estimaciones y la
# fiabilidad de las puntuaciones según el tamaño de la muestra, con el objetivo del
# usuario.
# -----------------------------------------------------------------------------
.tl_plot_sizes <- function(state, ggtheme = NULL, palette = NULL) {
    d <- state$lines
    d$panel <- factor(d$panel, levels = state$panels)
    d$line <- factor(d$line, levels = unique(d$line))
    target <- data.frame(panel = factor(state$panels, levels = state$panels), y = state$targets)
    # Both panels start at zero, so a small change does not look large.
    # ES: Ambos paneles empiezan en cero, para que un cambio pequeño no parezca grande.
    ends <- data.frame(panel = rep(target$panel, 2), n = min(d$n),
                       y = c(0, 0, max(state$targets[1] * 1.2, d$value[d$panel == state$panels[1]]), 1))
    plot <- ggplot2::ggplot(d, ggplot2::aes(x = n, y = value, colour = line, linetype = line,
                                            shape = line)) +
        ggplot2::geom_blank(data = ends, ggplot2::aes(x = n, y = y), inherit.aes = FALSE) +
        ggplot2::geom_hline(data = target, ggplot2::aes(yintercept = y), colour = "grey40",
                            linetype = "dashed", linewidth = 0.5) +
        ggplot2::geom_line(linewidth = 1) +
        ggplot2::geom_point(size = 2.6) +
        ggplot2::facet_wrap(~ panel, scales = "free_y") +
        ggplot2::scale_x_continuous(breaks = sort(unique(d$n)), trans = "log10",
                                    guide = ggplot2::guide_axis(check.overlap = TRUE)) +
        ggplot2::scale_linetype_manual(values = c("solid", "longdash", "solid", "longdash")) +
        ggplot2::scale_shape_manual(values = c(16, 17, 15, 18)) +
        ggplot2::labs(x = state$labels$x, y = NULL, colour = NULL, linetype = NULL, shape = NULL)
    plot <- .tl_finish(plot, ggtheme, legend.key.width = ggplot2::unit(2.2, "lines"),
                       panel.spacing.x = ggplot2::unit(1.4, "lines"),
                       strip.text = ggplot2::element_text(size = 11)) +
        ggplot2::guides(colour = ggplot2::guide_legend(nrow = 2),
                        linetype = ggplot2::guide_legend(nrow = 2),
                        shape = ggplot2::guide_legend(nrow = 2))
    if (!is.null(palette))
        plot <- plot + ggplot2::scale_colour_manual(values = rep_len(palette, 4))
    plot
}

# -----------------------------------------------------------------------------
# .tl_plot_designs()
#
# Average reliability of each design against the minutes that it takes (G18): up and
# to the left, more precision for the same time.
# ES: Fiabilidad media de cada diseño frente a los minutos que ocupa (G18): arriba y a
# la izquierda, más precisión en el mismo tiempo.
# -----------------------------------------------------------------------------
.tl_plot_designs <- function(state, ggtheme = NULL, palette = NULL) {
    d <- state$designs
    d$kind <- factor(d$kind, levels = state$kinds)
    room <- diff(range(d$minutes))
    room <- if (room > 0) room else max(d$minutes, 1)
    # Names of points that nearly touch go one above and the other below.
    # ES: Los nombres de puntos que casi se tocan van uno arriba y otro abajo.
    order <- order(d$minutes)
    d$side <- -1.1
    for (k in seq_along(order)[-1]) {
        i <- order[k]
        j <- order[k - 1]
        if (d$minutes[i] - d$minutes[j] < 0.22 * room &&
                abs(d$reliability[i] - d$reliability[j]) < 0.07)
            d$side[c(i, j)[order(d$reliability[c(i, j)])][1]] <- 2.1
    }
    plot <- ggplot2::ggplot(d, ggplot2::aes(x = minutes, y = reliability)) +
        ggplot2::geom_hline(yintercept = state$target, colour = "grey40", linetype = "dashed",
                            linewidth = 0.5) +
        ggplot2::geom_point(ggplot2::aes(colour = kind, shape = kind), size = 3.6) +
        ggplot2::geom_text(ggplot2::aes(label = name, vjust = side), size = 3.5,
                           show.legend = FALSE) +
        ggplot2::scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2),
                                    expand = c(0, 0, 0, 0.02)) +
        ggplot2::scale_x_continuous(limits = c(min(d$minutes) - 0.15 * room,
                                               max(d$minutes) + 0.15 * room)) +
        ggplot2::scale_shape_manual(values = c(16, 17, 15), drop = TRUE) +
        ggplot2::labs(x = state$labels$x, y = state$labels$y, colour = NULL, shape = NULL)
    plot <- .tl_finish(plot, ggtheme)
    if (!is.null(palette))
        plot <- plot + ggplot2::scale_colour_manual(
            values = stats::setNames(rep_len(palette, 3), state$kinds), drop = TRUE)
    plot
}
