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
# Viability of the estimation step with ThurMod and lavaan.
# ES: Viabilidad del paso de estimación con ThurMod y lavaan.
#
# ThurstoneLab does not estimate models yet. This script checks what the next
# version will rely on: that the ranks of blocks of three can be turned into
# the comparisons ThurMod expects, and that the model can be estimated.
#   1. FC (ThurMod's data) in five unlinked blocks of three, all statements
#      positive: reported, not required to converge (it did not in our runs).
#   2. FC with two extra blocks that link the design: must converge.
#   3. The bundled example (one reverse-keyed statement per block), with the
#      declared direction as sign of the starting loadings: must converge, with
#      every loading in the declared direction.
# ES: ThurstoneLab todavía no estima modelos. Este script comprueba aquello en
# lo que se apoyará la próxima versión: que los rangos de bloques de tres se
# pueden convertir en las comparaciones que espera ThurMod y que el modelo se
# puede estimar. 1: FC en cinco bloques sin enlazar, todo positivo; se informa,
# no se exige que converja. 2: FC con dos bloques que enlazan el diseño; debe
# converger. 3: el ejemplo incluido, con la dirección declarada como signo de
# las cargas iniciales; debe converger con todas las cargas en esa dirección.
#
# Run / Ejecutar: Rscript validation/thurmod_viability.R
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({
    library(ThurMod)
    library(lavaan)
})

# Comparisons ixiy = 1 when statement x is preferred over y (lower rank).
# ES: Comparaciones ixiy = 1 cuando se prefiere la afirmación x a la y (rango
# menor).
rank_to_pairs <- function(ranks, blocks) {
    names <- i.name(blocks)
    pairs <- pair.combn(blocks)
    out <- as.data.frame(lapply(seq_along(names), function(k)
        as.integer(ranks[, pairs[k, 1]] < ranks[, pairs[k, 2]])))
    stats::setNames(out, names)
}

# syntax.lavaan() starts every loading at +1 (and -1 for the second statement
# of a pair). Reverse-keyed statements start at the opposite sign.
# ES: syntax.lavaan() inicia todas las cargas en +1 (y -1 para la segunda
# afirmación de un par). Las inversas empiezan con el signo contrario.
signed_syntax <- function(blocks, itf, direction) {
    syntax <- syntax.lavaan(blocks, itf, "irt")
    for (i in which(direction < 0)) {
        syntax <- gsub(sprintf("start(1) * L%d *", i), sprintf("start(-1) * L%d *", i), syntax, fixed = TRUE)
        syntax <- gsub(sprintf("start(-1) * L_%d *", i), sprintf("start(1) * L_%d *", i), syntax, fixed = TRUE)
    }
    syntax
}

estimate <- function(title, data, blocks, itf, direction = rep(1, length(itf))) {
    time <- system.time(fit <- suppressWarnings(lavaan(
        signed_syntax(blocks, itf, direction), data = data, ordered = TRUE,
        auto.fix.first = FALSE, auto.th = TRUE, parameterization = "theta",
        estimator = "ULSMV")))[["elapsed"]]
    converged <- lavInspect(fit, "converged")
    cat(sprintf("\n%s\n  converged: %s, %.1f s\n", title, converged, time))
    if (!converged)
        return(invisible(list(converged = FALSE)))
    estimates <- suppressWarnings(parameterEstimates(fit))
    labels <- paste0("L", seq_along(itf))
    loadings <- estimates$est[match(labels, estimates$label)]
    r <- estimates[estimates$op == "~~" & grepl("^Trait", estimates$lhs) &
                       estimates$lhs != estimates$rhs, ]
    cat("  trait correlations (se):", paste(sprintf("%.2f (%.2f)", r$est, r$se), collapse = ", "), "\n")
    cat("  loadings in the declared direction:", sum(sign(loadings) == direction), "of",
        length(itf), "\n")
    print(round(fit.correct(1000, blocks, fitMeasures(fit, "chisq.scaled"), fitMeasures(fit, "df.scaled"),
                            fitMeasures(fit, "baseline.chisq.scaled"), fitMeasures(fit, "baseline.df.scaled")), 3))
    list(converged = TRUE, loadings = loadings, r = r$est)
}

utils::data("FC", "FC_raw", package = "ThurMod", envir = environment())

# FC_raw holds the number of the statement in each position, not the rank of
# each statement. order() turns one into the other.
# ES: FC_raw contiene el número de la afirmación en cada puesto, no el rango de
# cada afirmación. order() convierte una cosa en la otra.
ranks <- t(apply(FC_raw, 1, order))
in_order <- matrix(1:15, ncol = 3, byrow = TRUE)
linked <- rbind(in_order, c(2, 6, 7), c(5, 12, 13))
stopifnot(all(rank_to_pairs(ranks, linked) == FC[i.name(linked)]))
cat("Ranks of FC_raw turned into comparisons: equal to FC\n")

itf <- rep(1:3, 5)
invisible(estimate("FC, five unlinked blocks, all positive", rank_to_pairs(ranks, in_order), in_order, itf))
fit <- estimate("FC, seven linked blocks, all positive", rank_to_pairs(ranks, linked), linked, itf)
stopifnot(fit$converged)

example <- utils::read.csv("data/thurstonelab_blocks3.csv")[-1]
direction <- ifelse(grepl("_r$", names(example)), -1, 1)
blocks <- matrix(1:30, ncol = 3, byrow = TRUE)
fit <- estimate("Bundled example, ten unlinked blocks, one reverse-keyed statement each",
                rank_to_pairs(as.matrix(example), blocks), blocks, rep(1:3, 10), direction)
stopifnot(fit$converged, all(sign(fit$loadings) == direction), all(abs(fit$r) < 0.25))
cat("\nThurMod", as.character(utils::packageVersion("ThurMod")), "and lavaan",
    as.character(utils::packageVersion("lavaan")), "estimate the example.\n")
