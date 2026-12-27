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
    # An impossible value comes before a missing or a repeated one.
    # ES: Un valor imposible va antes que uno ausente o repetido.
    check(list(c(9, NA, 1), c(9, 9, 1)), "places", 3, c("invalid", "invalid"))
})

# Values that ranks cannot have: they used to be read as an order.
# ES: Valores que los rangos no pueden tener: antes se leían como un orden.
wrongRanks <- list(zero = c(0, 1, 2), large = c(1, 2, 99), half = c(1, 1.5, 3),
                   negative = c(-1, 1, 2), infinite = c(1, Inf, 2), missing = c(7, NA, 1),
                   tied = c(5, 5, 1))

test_that("ranks that are not 1 to k give no comparison", {
    for (highest in c(FALSE, TRUE)) {
        b <- read(wrongRanks, "ranks", 3, highest_preferred = highest)
        expect_identical(b$status, rep("invalid", length(wrongRanks)))
        expect_true(all(is.na(b$y)))
        expect_equal(unname(b$impossible), c(4, 3, 1))
    }
    # The same rank is right or impossible according to the size of the block.
    # ES: El mismo rango es correcto o imposible según el tamaño del bloque.
    expect_identical(read(list(c(4, 1, 2, 3)), "ranks", 4)$status, "ordered")
    expect_identical(read(list(c(3, 1)), "ranks", 2)$status, "invalid")
})

test_that("text in a column of ranks is impossible, and an empty cell is missing", {
    data <- data.frame(a = c("1", "first", "", "2"), b = c("2", "2", "2", "1"),
                       c = c("3", "3", "3", "3"))
    b <- ThurstoneLab:::.tl_read_block(ThurstoneLab:::.tl_read_numbers(data, names(data)), "ranks", 3)
    expect_identical(b$status, c("ordered", "invalid", "incomplete", "ordered"))
    expect_true(all(is.na(b$y[2:3, ])))
    expect_equal(unname(b$impossible), c(1, 0, 0))
})

test_that("impossible ranks are counted in the table, by column and in the findings", {
    data <- rankedData()
    data$a1[1:2] <- 0L
    data$b1[3] <- 99L
    data$c2 <- as.numeric(data$c2)
    data$c2[4] <- 1.5
    res <- runTfc(data = data)
    t <- res$blockTable$asDF
    expect_equal(as.numeric(t$impossible), c(3, 1, 0))
    expect_equal(as.numeric(t$ordered), c(17, 19, 20))
    expect_match(as.character(t$status[1]), "Impossible values")
    expect_match(res$blockTable$notes$impossible$note, "Impossible values: 4", fixed = TRUE)
    expect_match(res$blockTable$notes$impossible$note, "whole numbers from 1 to 3", fixed = TRUE)
    expect_match(res$blockTable$notes$impossible$note, "a1 (2), b1 (1), c2 (1)", fixed = TRUE)
    expect_match(res$keySummary$content, "does not have: 1 and 2 (4 values in all)", fixed = TRUE)
})

test_that("ratings above the size of the block are not read as ranks", {
    # Every person gives some rating above 3 in each block, without ties.
    # ES: Cada persona da alguna puntuación mayor que 3 en cada bloque, sin empates.
    data <- rankedData()
    data[] <- as.list(c(5, 6, 7, 1, 2, 3, 4, 5, 6))
    res <- runTfc(data = data, estimate = TRUE)
    t <- res$blockTable$asDF
    expect_equal(as.numeric(t$impossible), rep(20, 3))
    expect_equal(as.numeric(t$ordered), rep(0, 3))
    answers <- ThurstoneLab:::.tl_answers(design(reversed = "a1"), data)
    expect_true(all(is.na(unlist(answers$y))))
    expect_true(length(noticesOf(res)) > 0)
    # The limit: ratings that happen to be 1, 2 and 3 cannot be told from an order.
    # ES: El límite: puntuaciones que resultan ser 1, 2 y 3 no se distinguen de un orden.
    expect_identical(read(list(c(1, 3, 2)), "ranks", 3)$status, "ordered")
})

# The R code of the report reads the answers as the module does.
# ES: El código R del informe lee las respuestas como el módulo.
test_that("the R code leaves out the same persons and gives the same comparisons", {
    block <- c("s1", "s2", "s3")
    answers <- list(
        ranks = c(wrongRanks, list(good = c(2, 1, 3), other = c(3, 1, 2), ties = c(1, 1, 2))),
        places = list(c(2, 1, 3), c(3, 1, 2), c(0, 1, 2), c(1, 1.5, 2), c(1, 2, 7)),
        pairs = list(c(1, 1, 0), c(2, 1, 1), c(3, 1, 1), c(1, 0.5, 1), c(1, 0, 1)),
        best_worst = list(c(2, 3), c(3, 1), c(0, 1), c(2, 9), c(2, 2)))
    for (format in names(answers)) {
        x <- unname(do.call(rbind, answers[[format]]))
        data <- as.data.frame(x)
        # The last column as text, with a value that is not a number.
        # ES: La última columna como texto, con un valor que no es un número.
        data[[ncol(x)]] <- as.character(data[[ncol(x)]])
        data <- rbind(data, data[1, ])
        data[nrow(data), ncol(x)] <- "none"
        for (highest in c(FALSE, format == "ranks")) {
            read <- ThurstoneLab:::.tl_read_block(
                ThurstoneLab:::.tl_read_numbers(data, names(data)), format, 3, highest)
            code <- ThurstoneLab:::.tl_code_answers(format, highest, names(data))
            env <- list2env(list(data = data, statements = block, blocks = matrix(1:3, 1),
                                 block_names = matrix(block, 1)))
            eval(parse(text = code), env)
            ordered <- read$status == "ordered"
            expect_equal(unname(which(env$strict)), which(ordered), info = format)
            expect_equal(unname(env$y), read$y[ordered, , drop = FALSE], info = format)
        }
    }
})

test_that("answers stored as text or factors are read by their values", {
    x <- ThurstoneLab:::.tl_read_numbers(
        data.frame(a = factor(c("10", "2")), b = c("3", "x")), c("a", "b"))
    expect_equal(x, cbind(c(10, 2), c(3, Inf)))
    x <- ThurstoneLab:::.tl_read_numbers(data.frame(a = c("1", " 2 ", "", NA, "NA", "two")), "a")
    expect_equal(x, cbind(c(1, 2, NA, NA, NA, Inf)))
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
