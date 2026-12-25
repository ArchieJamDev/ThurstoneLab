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
# Small designs written by hand, shared by the tests.
# ES: Diseños pequeños escritos a mano, compartidos por las pruebas.
# -----------------------------------------------------------------------------

trait <- function(label, ...) list(label = label, vars = as.list(c(...)))
block <- function(s1 = NULL, s2 = NULL, s3 = NULL, s4 = NULL)
    list(s1 = s1, s2 = s2, s3 = s3, s4 = s4)

# Three traits of three statements; `a1` is reverse-keyed in most tests.
# ES: Tres rasgos de tres afirmaciones; `a1` es inversa en casi todas las
# pruebas.
threeTraits <- function() list(
    trait("Trait A", "a1", "a2", "a3"),
    trait("Trait B", "b1", "b2", "b3"),
    trait("Trait C", "c1", "c2", "c3"))

unlinkedBlocks <- function() list(
    block("a1", "b1", "c1"), block("a2", "b2", "c2"), block("a3", "b3", "c3"))

# Move the statements in `reversed` to the reverse-keyed list of their trait.
# ES: Pasar las afirmaciones de `reversed` a la lista inversa de su rasgo.
keyed <- function(traits, reversed) lapply(traits, function(t) {
    vars <- as.character(unlist(t$vars))
    list(label = t$label, vars = as.list(setdiff(vars, reversed)),
         reversed = as.list(intersect(vars, reversed)))
})

design <- function(traits = threeTraits(), reversed = character(0), blocks = unlinkedBlocks())
    ThurstoneLab:::.tl_design(keyed(traits, reversed), blocks)

# Ranks 1-3 within each block, always in the same known order.
# ES: Rangos 1-3 dentro de cada bloque, siempre en un orden conocido.
rankedData <- function(n = 20) {
    data.frame(a1 = rep(1L, n), a2 = 2L, a3 = 3L, b1 = 2L, b2 = 3L, b3 = 1L,
               c1 = 3L, c2 = 1L, c3 = 2L)
}

runTfc <- function(data = rankedData(), traits = threeTraits(), reversed = "a1",
                   blocks = unlinkedBlocks(), ...)
    ThurstoneLab::tfc(data = data, traits = keyed(traits, reversed), blocks = blocks, ...)

designValue <- function(res, element) {
    d <- res$design$asDF
    as.character(d$value[d$element == element])
}

# Persons with known traits who answer blocks of any size, in any format. Each
# statement keeps its utility in all its blocks. `text` declares the design.
# ES: Personas con rasgos conocidos que responden bloques de cualquier tamaño, en
# cualquier formato. Cada afirmación conserva su utilidad en todos sus bloques.
# `text` declara el diseño.
simulateBlocks <- function(blocks, trait_no, loading, n = 600, r = 0.3, seed = 1) {
    withr::local_seed(seed)
    n_traits <- max(trait_no)
    correlation <- matrix(r, n_traits, n_traits)
    diag(correlation) <- 1
    theta <- matrix(stats::rnorm(n * n_traits), n) %*% chol(correlation)
    mean <- stats::runif(length(loading), -0.4, 0.4)
    utility <- vapply(seq_along(loading), function(i) mean[i] + loading[i] * theta[, trait_no[i]] +
        sqrt(1 - loading[i]^2) * stats::rnorm(n), numeric(n))
    name <- paste0("q", seq_along(loading))
    lines <- c(vapply(seq_len(n_traits), function(k) {
        own <- trait_no == k
        paste0("T", k, ": ", paste0(ifelse(loading[own] < 0, "-", ""), name[own], collapse = ", "))
    }, character(1)), apply(blocks, 1, function(b) paste(name[b], collapse = ", ")))
    list(theta = theta, loading = loading, mean = mean, name = name, size = ncol(blocks),
         text = paste(lines, collapse = "\n"),
         utility = lapply(seq_len(nrow(blocks)), function(b) utility[, blocks[b, ]]))
}

# The answers of simulateBlocks() in one format, block after block.
# ES: Las respuestas de simulateBlocks() en un formato, bloque tras bloque.
answersAs <- function(sim, format) {
    columns <- do.call(cbind, lapply(sim$utility, function(u) {
        places <- t(apply(-u, 1, order))
        pairs <- utils::combn(ncol(u), 2)
        switch(format, ranks = t(apply(-u, 1, rank)), places = places,
               pairs = 2 - (u[, pairs[1, ], drop = FALSE] > u[, pairs[2, ], drop = FALSE]),
               best_worst = places[, c(1, ncol(u))], best = places[, 1, drop = FALSE])
    }))
    as.data.frame(columns)
}

runText <- function(sim, format, data = answersAs(sim, format), ...)
    ThurstoneLab::tfc(data = data, declare = "text", designText = sim$text, format = format,
                      blockSize = c("two", "three", "four")[sim$size - 1],
                      answers = names(data), ...)

# Three traits in blocks of three with mixed directions.
# ES: Tres rasgos en bloques de tres con direcciones mezcladas.
threeByThree <- function(n_blocks = 6, n = 600, links = 0, seed = 1) {
    size <- 3 * n_blocks
    withr::with_seed(seed, loading <- stats::runif(size, 0.55, 0.85))
    loading[seq_len(n_blocks) * 3 - rep_len(2:0, n_blocks)] <-
        -loading[seq_len(n_blocks) * 3 - rep_len(2:0, n_blocks)]
    blocks <- matrix(seq_len(size), ncol = 3, byrow = TRUE)
    if (links > 0)
        blocks <- rbind(blocks, t(vapply(seq_len(links), function(i)
            c(3 * i - 2, 3 * i + 2, 3 * (i + 1) %% size + 3), numeric(3))))
    simulateBlocks(blocks, rep_len(1:3, size), loading, n, seed = seed)
}

noticesOf <- function(res) unlist(lapply(res$items, function(item)
    if (inherits(item, "Notice")) item$content))

# The solution must recover the loadings and the scores must cover the traits.
# ES: La solución debe recuperar las cargas y las puntuaciones deben cubrir los
# rasgos.
expect_recovers <- function(res, sim, tolerance = 0.25) {
    expect_null(noticesOf(res))
    l <- res$loadings$asDF
    truth <- sim$loading[match(as.character(l$statement), sim$name)]
    expect_lt(max(abs(l$std - truth)), tolerance)
    scores <- res$fit$state$scores
    inside <- colMeans(abs(scores$score - sim$theta) < 1.96 * scores$se)
    expect_true(all(inside > 0.90 & inside < 0.985), info = paste(inside, collapse = " "))
}

complete <- local({
    value <- NULL
    function() {
        if (is.null(value))
            value <<- list(sim = threeByThree(8, 700))
        value$sim
    }
})
