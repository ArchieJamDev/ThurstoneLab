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
block <- function(s1 = NULL, s2 = NULL, s3 = NULL) list(s1 = s1, s2 = s2, s3 = s3)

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
