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
# Block design: values worked out by hand for small designs.
# ES: Diseño de bloques: valores calculados a mano en diseños pequeños.
# -----------------------------------------------------------------------------

test_that("unlinked blocks: comparisons, groups and extra blocks", {
    d <- design(reversed = "a1")
    expect_identical(d$type, "unlinked")
    expect_identical(d$status, rep("ok", 3))
    expect_equal(nrow(d$pairs), 9)
    expect_true(all(d$pairs$between))
    # a1 is reverse-keyed and meets b1 and c1.
    # ES: a1 es inversa y se compara con b1 y c1.
    expect_equal(sum(d$pairs$opposite), 2)
    expect_equal(d$n_groups, 3)
    # One block of three can join the three groups.
    # ES: Un bloque de tres puede unir los tres grupos.
    expect_equal(d$links_needed, 1)
    expect_length(d$never, 0)
})

test_that("a chain of shared statements links the design", {
    d <- design(blocks = c(unlinkedBlocks(), list(block("a1", "b2", "c3"))))
    expect_identical(d$type, "linked")
    expect_equal(d$n_groups, 1)
    expect_equal(d$links_needed, 0)
    expect_equal(d$statements$times[d$statements$statement == "a1"], 2)
})

test_that("some shared statements without one group is partially linked", {
    d <- design(blocks = c(unlinkedBlocks(), list(block("a1", "b1", "c2"))))
    expect_identical(d$type, "partial")
    expect_equal(d$n_groups, 2)
    expect_equal(d$links_needed, 1)
})

test_that("each kind of wrong block has its own status and is left out", {
    d <- design(blocks = list(
        block(), block("a1", "b1"), block("a1", "a1", "b1"),
        block("a1", "b1", "zz"), block("a1", "a2", "a3"), block("a2", "b2", "c2")))
    expect_identical(d$status, c("empty", "short", "repeated", "undeclared", "single", "ok"))
    expect_equal(d$usable, 5:6)
    expect_equal(nrow(d$pairs), 6)
    expect_equal(sum(d$pairs$between), 3)
})

test_that("traits that never meet are named", {
    d <- design(blocks = list(block("a1", "a2", "b1"), block("b2", "b3", "c1")))
    expect_identical(d$never, "Trait A – Trait C")
})

test_that("no blocks and no statements give an empty design", {
    d <- design(blocks = list())
    expect_identical(d$type, "none")
    expect_equal(nrow(d$pairs), 0)
    d <- design(traits = list(trait("A"), trait("B")), blocks = list())
    expect_equal(nrow(d$statements), 0)
})

test_that("a statement in two traits keeps the first and is reported", {
    d <- design(traits = list(trait("A", "x", "y"), trait("B", "y", "z")), blocks = list())
    expect_identical(d$repeated, "y")
    expect_identical(d$statements$trait[d$statements$statement == "y"], "A")
})

test_that("each list of a trait gives the direction of its statements", {
    traits <- list(list(label = "A", vars = list("a1"), reversed = list("a2", "a3")),
                   list(label = "B", vars = list(), reversed = list("b1")))
    s <- ThurstoneLab:::.tl_design(traits, list())$statements
    expect_identical(s$statement, c("a1", "a2", "a3", "b1"))
    expect_identical(s$direction, c(1L, -1L, -1L, -1L))
    expect_identical(s$trait, c("A", "A", "A", "B"))
})

test_that("a statement in both lists of a trait keeps the first and is reported", {
    d <- ThurstoneLab:::.tl_design(
        list(list(label = "A", vars = list("x"), reversed = list("x", "y"))), list())
    expect_identical(d$repeated, "x")
    expect_identical(d$statements$direction, c(1L, -1L))
})

test_that("trait names: empty gets a default, equal ones stay apart", {
    d <- design(traits = list(trait("", "x"), trait("A", "y"), trait("A", "z")), blocks = list())
    expect_identical(d$traits, c("Trait 1", "A", "A 1"))
})

test_that("ranks: strict order, ties and incomplete rows", {
    data <- data.frame(x = c(1, 1, NA, 3), y = c(2, 1, 2, 1), z = c(3, 3, 3, 2))
    expect_equal(ThurstoneLab:::.tl_check_ranks(data, c("x", "y", "z")),
                 list(ordered = 2L, tied = 1L, incomplete = 1L))
})

test_that("ranks stored as factors are read by their values", {
    data <- data.frame(x = factor(c(10, 1)), y = factor(c(2, 2)), z = factor(c(3, 1)))
    expect_equal(ThurstoneLab:::.tl_check_ranks(data, c("x", "y", "z")),
                 list(ordered = 1L, tied = 1L, incomplete = 0L))
})

test_that("the R code parses and declares the same design", {
    d <- design(traits = list(trait("Uno \"1\"", "a b", "ñandú"), trait("B\\", "it's", "d"),
                              trait("C", "e", "f")),
                reversed = "ñandú",
                blocks = list(block("e", "a b", "it's"), block("ñandú", "d", "f")))
    code <- ThurstoneLab:::.tl_design_code(d)
    env <- new.env()
    for (e in as.list(parse(text = code, encoding = "UTF-8")))
        if (as.character(e[[1]])[1] == "<-") eval(e, env)
    # Listed in the order of the blocks.
    # ES: Listadas en el orden de los bloques.
    expect_identical(env$statements, c("e", "a b", "it's", "ñandú", "d", "f"))
    at <- match(env$statements, d$statements$statement)
    expect_identical(env$traits[env$itf], d$statements$trait[at])
    expect_equal(env$direction, d$statements$direction[at])
    chosen <- apply(env$blocks, 1, function(b) sort(env$statements[b]))
    expect_identical(chosen, apply(d$blocks, 1, sort))
})
