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
# Estimation with every size and format, linked blocks and the other models.
# ES: Estimación con todos los tamaños y formatos, bloques enlazados y los demás
# modelos.
# -----------------------------------------------------------------------------

test_that("the complete formats give exactly the same results", {
    sim <- complete()
    ranks <- runText(sim, "ranks", estimate = TRUE)
    expect_recovers(ranks, sim)
    for (format in c("places", "pairs", "best_worst")) {
        other <- runText(sim, format, estimate = TRUE)
        expect_equal(other$loadings$asDF, ranks$loadings$asDF, info = format)
        expect_equal(other$fit$state$scores, ranks$fit$state$scores, info = format)
    }
})

test_that("blocks of two are estimated without corrected degrees of freedom", {
    # Every pair of traits meets with equal and with opposite directions.
    # ES: Cada par de rasgos se compara con direcciones iguales y opuestas.
    withr::with_seed(3, loading <- stats::runif(30, 0.6, 0.85) *
                         rep(c(1, 1, 1, -1, -1, 1, 1, -1, 1, 1), 3))
    sim <- simulateBlocks(matrix(1:30, ncol = 2, byrow = TRUE),
                          rep(c(1, 2, 3, 1, 2, 3), 5), loading, n = 1000, seed = 3)
    res <- runText(sim, "best", estimate = TRUE)
    expect_recovers(res, sim, 0.35)
    f <- res$fit$asDF
    expect_equal(f$df, 15 * 14 / 2 + 15 - f$free)
    expect_no_match(res$methods$content, "redundant")
})

test_that("blocks of four are estimated", {
    withr::with_seed(4, loading <- stats::runif(20, 0.6, 0.85))
    loading[c(1, 6, 11, 16, 17)] <- -loading[c(1, 6, 11, 16, 17)]
    sim <- simulateBlocks(matrix(1:20, ncol = 4, byrow = TRUE), rep_len(1:4, 20), loading, seed = 4)
    res <- runText(sim, "ranks", estimate = TRUE)
    expect_recovers(res, sim)
    # Three redundant comparisons per block of four: 6 pairs from 3 differences.
    # ES: Comparaciones redundantes de un bloque de cuatro.
    expect_match(res$methods$content, "5 blocks of 4")
})

test_that("linked blocks read one column per statement and block", {
    sim <- threeByThree(6, 700, links = 3)
    res <- runText(sim, "ranks", estimate = TRUE)
    expect_equal(designValue(res, "Comparisons"), "27 (27 between traits)")
    expect_recovers(res, sim)
    expect_match(res$methods$content, "appeared in several blocks")
    expect_match(res$methods$content, "factor obtained by simulation")
    # The same design with one column per statement cannot be estimated.
    # ES: El mismo diseño con una columna por afirmación no se puede estimar.
    boxes <- ThurstoneLab::tfc(
        data = stats::setNames(answersAs(sim, "ranks")[1:18], sim$name),
        traits = lapply(1:3, function(k) trait(paste0("T", k), sim$name[seq(k, 18, 3)])),
        blocks = c(lapply(1:6, function(i) as.list(sim$name[3 * i - 2:0])) |>
                       lapply(function(b) do.call(block, b)), list(block("q1", "q5", "q9"))),
        estimate = TRUE)
    expect_match(noticesOf(boxes), "choose As text")
})
