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
# Answers in every format, against cases written by hand, and the design as text.
# ES: Respuestas en todos los formatos, frente a casos escritos a mano, y el
# diseño como texto.
# -----------------------------------------------------------------------------

read <- function(x, format, size, ...)
    ThurstoneLab:::.tl_read_block(do.call(rbind, x), format, size, ...)

# The order is 2nd, 1st, 3rd statement: pairs 1-2 = 0, 1-3 = 1, 2-3 = 1.
# ES: El orden es 2.ª, 1.ª y 3.ª afirmación: pares 1-2 = 0, 1-3 = 1, 2-3 = 1.
test_that("the same order gives the same comparisons in every format", {
    expected <- rbind(c(0, 1, 1))
    expect_equal(read(list(c(2, 1, 3)), "ranks", 3)$y, expected)
    expect_equal(read(list(c(2, 3, 1)), "ranks", 3, highest_preferred = TRUE)$y, expected)
    expect_equal(read(list(c(2, 1, 3)), "places", 3)$y, expected)
    expect_equal(read(list(c(0, 1, 1)), "pairs", 3)$y, expected)
    expect_equal(read(list(c(2, 1, 1)), "pairs", 3)$y, expected)
    expect_equal(read(list(c(2, 3)), "best_worst", 3)$y, expected)
})

# Ranks and places differ in an order that is not its own inverse.
# ES: Rangos y lugares difieren en un orden que no es su propio inverso.
test_that("ranks and places are not confused", {
    # Order 3, 1, 2. ES: Orden 3, 1, 2.
    expect_equal(read(list(c(2, 3, 1)), "ranks", 3)$y, read(list(c(3, 1, 2)), "places", 3)$y)
    expect_equal(read(list(c(3, 1, 2)), "places", 3)$y, rbind(c(1, 0, 0)))
})

test_that("partial answers leave the unknown comparisons empty", {
    # Four statements: 3rd most, 1st least preferred; 2-4 is not told.
    # ES: Cuatro afirmaciones: la 3.ª es la más y la 1.ª la menos preferida; el
    # par 2-4 no se conoce.
    b <- read(list(c(3, 1)), "best_worst", 4)
    expect_identical(b$status, "partial")
    expect_equal(b$y, rbind(c(0, 0, 0, 0, NA, 1)))
    b <- read(list(2), "best", 3)
    expect_equal(b$y, rbind(c(0, NA, 1)))
    expect_identical(read(list(2), "best", 2)$status, "ordered")
})

test_that("each kind of wrong answer has its own status and no comparison", {
    check <- function(x, format, size, status) {
        b <- read(x, format, size)
        expect_identical(b$status, status)
        expect_true(all(is.na(b$y)))
    }
    check(list(c(1, 1, 3), c(NA, 1, 2)), "ranks", 3, c("tied", "incomplete"))
    check(list(c(1, 4, 2), c(2, 2, 3), c(1.5, 2, 3)), "places", 3, c("invalid", "tied", "invalid"))
    check(list(c(1, 0, 1), c(1, 3, 1)), "pairs", 3, c("circular", "invalid"))
    check(list(c(2, 2), c(0, 1)), "best_worst", 3, c("tied", "invalid"))
    check(list(5, NA), "best", 4, c("invalid", "incomplete"))
})

test_that("answers stored as text or factors are read by their values", {
    x <- ThurstoneLab:::.tl_read_numbers(
        data.frame(a = factor(c("10", "2")), b = c("3", "x")), c("a", "b"))
    expect_equal(x, cbind(c(10, 2), c(3, NA)))
})

test_that("the design is read from text, with its problems named", {
    d <- ThurstoneLab:::.tl_read_text(paste(
        "Openness: o1, -o2 , o3", "", "Two words: w1, -w2", "o1, w1", "o2, w2", "Empty:", sep = "\n"))
    expect_identical(vapply(d$traits, function(t) t$label, ""), c("Openness", "Two words")[1:2])
    s <- ThurstoneLab:::.tl_design(d$traits, d$blocks, size = 2)
    expect_identical(s$statements$statement, c("o1", "o3", "o2", "w1", "w2"))
    expect_equal(s$statements$direction, c(1, 1, -1, 1, -1))
    expect_identical(s$status, c("ok", "ok"))
    expect_true(length(d$unread) == 1)
    long <- ThurstoneLab:::.tl_design(d$traits, list(c("o1", "o2", "w1")), size = 2)
    expect_identical(long$status, "long")
})

test_that("the size of the block is respected in the design", {
    traits <- lapply(LETTERS[1:4], function(k) trait(k, paste0(tolower(k), 1:4)))
    blocks <- lapply(1:4, function(i) block(paste0("a", i), paste0("b", i), paste0("c", i),
                                           paste0("d", i)))
    d <- ThurstoneLab:::.tl_design(traits, blocks, size = 4)
    expect_equal(nrow(d$pairs), 24)
    # One block of four can join four groups; pairs need three.
    # ES: Un bloque de cuatro puede unir cuatro grupos; con pares hacen falta
    # tres.
    expect_equal(d$links_needed, 1)
    d <- ThurstoneLab:::.tl_design(traits, lapply(1:4, function(i)
        block(paste0("a", i), paste0("b", i))), size = 2)
    expect_equal(d$links_needed, 3)
    layout <- ThurstoneLab:::.tl_map_layout(d$blocks, d$usable)
    expect_false(anyNA(layout$nodes$x))
})

test_that("a wrong number of columns is never read as if it fitted", {
    sim <- threeByThree(n = 30)
    data <- answersAs(sim, "ranks")
    res <- runText(sim, "ranks", data[-1], estimate = TRUE)
    expect_match(res$keySummary$content, "17 columns of answers, but this design and format need 18")
    expect_match(noticesOf(res), "no answers to read")
})

test_that("wrong answers are counted in the table and named", {
    sim <- threeByThree(n = 30)
    data <- answersAs(sim, "pairs")
    data[1, 1:3] <- c(1, 2, 1)
    data[2, 4] <- 9
    data[3, 7] <- NA
    b <- runText(sim, "pairs", data)
    t <- b$blockTable$asDF
    expect_equal(as.numeric(t$circular), c(1, 0, 0, 0, 0, 0))
    expect_equal(as.numeric(t$impossible), c(0, 1, 0, 0, 0, 0))
    expect_equal(as.numeric(t$ordered), c(29, 29, 29, 30, 30, 30))
    expect_match(b$keySummary$content, "declared format does not have: 2")
    expect_match(b$keySummary$content, "circular answers")
})

test_that("almost unanimous comparisons and unbalanced desirability are named", {
    data <- rankedData()
    data[1:8, c("a1", "b1")] <- rep(2:1, each = 8)
    res <- runTfc(data = data, desirability = "a1 5\nb1: 1\nc1, 2\nzz 3\nb2 1\na2 1\nc2 1.5")
    c <- res$choices$asDF
    expect_equal(as.numeric(c$p[1]), 12 / 20)
    expect_equal(as.numeric(c$p[2]), 1)
    expect_match(res$keySummary$content, "a1 – c1")
    d <- res$desirabilityTable$asDF
    expect_equal(as.numeric(d$range[1:2]), c(4, 0.5))
    expect_match(as.character(d$review[1]), "Unbalanced")
    expect_match(as.character(d$review[3]), "No value for a3, b3 and c3")
    expect_match(res$desirabilityInterp$content, "than 1: 1\\.")
})

test_that("names without a value, as the button writes them, declare nothing yet", {
    expect_length(unlist(ThurstoneLab:::.tl_read_values("a1: \nb1:\nc1: ")), 0)
    read <- ThurstoneLab:::.tl_read_values("a1: 4\nb1: \nc1: 3")
    expect_equal(unname(unlist(read$values)), c(4, 3))
    expect_length(read$unread, 0)
})
