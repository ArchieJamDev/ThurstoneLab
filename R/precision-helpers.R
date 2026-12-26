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
# Precision of the scores along each trait.
# ES: Precisión de las puntuaciones a lo largo de cada rasgo.
#
# The information of a block is the one of the whole answer given to it (Frick,
# 2023), not the sum of its comparisons, which would count the same thing twice.
# The prior of the scores adds its own (the inverse of the trait correlations), so
# the errors are those of the scores that the module gives.
# ES: La información de un bloque es la de la respuesta completa que se le da
# (Frick, 2023), no la suma de sus comparaciones, que contaría dos veces lo mismo.
# La distribución previa de las puntuaciones añade la suya (la inversa de las
# correlaciones entre rasgos), así que los errores son los de las puntuaciones que
# da el módulo.
#
# In a forced choice the precision in one trait depends on the others. For each
# score in a trait, the error is the typical one of the persons with that score:
# the rest of their traits take the values that the model expects for them.
# ES: En una elección forzada, la precisión en un rasgo depende de los demás. Para
# cada puntuación en un rasgo, el error es el típico de las personas con esa
# puntuación: sus demás rasgos toman los valores que el modelo espera de ellas.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .tl_information()
#
# Expected information of the whole questionnaire at each row of `theta`: over
# every answer that the format allows, the square of the slope of its
# probability divided by that probability.
# ES: Información esperada de todo el cuestionario en cada fila de `theta`: sobre
# cada respuesta que permite el formato, el cuadrado de la pendiente de su
# probabilidad entre esa probabilidad.
#
# Output: array persons x traits x traits.
# -----------------------------------------------------------------------------
.tl_information <- function(theta, input, pars) {
    n <- nrow(theta)
    n_traits <- ncol(theta)
    # Every possible answer to each block, one per row.
    # ES: Toda respuesta posible a cada bloque, una por fila.
    answers <- .tl_orders(ncol(input$blocks))$y
    answers <- do.call(cbind, rep(list(answers), nrow(input$blocks)))
    if (input$partial)
        answers <- .tl_forget(answers, input)
    out <- array(0, c(n, n_traits, n_traits))
    for (term in .tl_order_terms(answers, input$blocks, pars)) {
        p <- numeric(n)
        slope <- matrix(0, n, n_traits)
        for (region in term$regions) {
            x <- sweep(theta %*% t(region$slope), 2, region$mean, `+`)
            one <- .tl_orthant(x, region$r, nodes = 16)
            p <- p + one$p
            slope <- slope + one$gradient %*% region$slope
        }
        p <- pmax(p, 1e-12)
        for (j in which(colSums(abs(slope)) > 0)) for (k in which(colSums(abs(slope)) > 0))
            out[, j, k] <- out[, j, k] + slope[, j] * slope[, k] / p
    }
    out
}

# -----------------------------------------------------------------------------
# .tl_precision_curve()
#
# Typical standard error of the persons with each score in each trait.
# ES: Error estándar típico de las personas con cada puntuación en cada rasgo.
#
# factor - correction of the errors with repeated statements
#   (.tl_linked_factor()), or NULL.
# ES: factor - corrección de los errores con afirmaciones repetidas, o NULL.
#
# Output: data.frame(trait, level: the score, se).
# -----------------------------------------------------------------------------
.tl_precision_curve <- function(input, pars, correlation, factor = NULL,
                                levels = seq(-3, 3, if (ncol(input$blocks) == 4) 0.5 else 0.25),
                                n_nodes = 32, checkpoint = function() NULL) {
    n_traits <- ncol(correlation)
    prior <- solve(correlation)
    node <- .tl_normal_nodes(n_nodes, n_traits - 1)
    do.call(rbind, lapply(seq_len(n_traits), function(k) {
        checkpoint()
        rest <- setdiff(seq_len(n_traits), k)
        spread <- correlation[rest, rest, drop = FALSE] - tcrossprod(correlation[rest, k])
        others <- node %*% chol(spread)
        theta <- matrix(0, length(levels) * n_nodes, n_traits)
        theta[, k] <- rep(levels, each = n_nodes)
        theta[, rest] <- others[rep(seq_len(n_nodes), length(levels)), ] +
            outer(theta[, k], correlation[rest, k])
        information <- .tl_information(theta, input, pars)
        variance <- vapply(seq_len(nrow(theta)), function(i)
            solve(information[i, , ] + prior)[k, k], numeric(1))
        data.frame(trait = input$traits[k], level = levels,
                   se = sqrt(colMeans(matrix(variance, n_nodes))) *
                       (if (is.null(factor)) 1 else factor[k]), stringsAsFactors = FALSE)
    }))
}

# -----------------------------------------------------------------------------
# .tl_precise_range()
#
# Lowest and highest scores with a reliability of `reliability` or more, or NULL.
# With the standard deviation of the trait at 1, the reliability at a score is
# 1 - SE^2.
# ES: Puntuaciones mínima y máxima con una fiabilidad de `reliability` o más, o
# NULL. Con la desviación estándar del rasgo en 1, la fiabilidad en una puntuación
# es 1 - EE^2.
# -----------------------------------------------------------------------------
.tl_precise_range <- function(level, se, reliability = 0.70) {
    good <- which(1 - se^2 >= reliability)
    if (length(good) == 0) NULL else range(level[good])
}
