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
# The analysis as jamovi runs it: each stage of an unfinished declaration must
# give a result, never an error.
# ES: El análisis como lo ejecuta jamovi: cada etapa de una declaración sin
# terminar debe dar un resultado, nunca un error.
# -----------------------------------------------------------------------------

test_that("without statements only the introduction is shown", {
    # An empty data set: jmvcore::select() cannot take zero columns of a data
    # set that has some. jamovi itself passes no data in this case.
    # ES: Datos vacíos: jmvcore::select() no puede tomar cero columnas de unos
    # datos que tienen alguna. jamovi mismo no pasa datos en este caso.
    res <- ThurstoneLab::tfc(data = data.frame())
    expect_match(res$intro$content, "block", ignore.case = TRUE)
    expect_true(res$intro$visible)
    for (item in c("keySummary", "design", "blockTable", "balance", "blockMap", "pairMatrix",
                   "designInterp", "decision", "report", "reportCode"))
        expect_false(res[[item]]$visible, info = item)
})

test_that("statements without blocks show the design and nothing to draw", {
    res <- runTfc(blocks = list())
    expect_true(res$design$visible)
    expect_false(res$blockTable$visible)
    expect_false(res$blockMap$visible)
    expect_match(res$keySummary$content, "no complete blocks yet")
})

test_that("a complete design fills every result", {
    res <- runTfc()
    for (one in list(c("Statements", 9), c("Reverse-keyed statements", 1), c("Declared blocks", 3),
                     c("Complete blocks", 3), c("Comparisons", 9), c("Comparisons between traits", 9)))
        expect_equal(designValue(res, one[1]), as.numeric(one[2]), info = one[1])
    expect_match(res$design$notes$type$note, "Unlinked blocks")
    b <- res$blockTable$asDF
    expect_equal(as.numeric(b$ordered), rep(20, 3))
    expect_equal(as.numeric(b$opposite), c(2, 0, 0))
    expect_equal(nrow(res$balance$asDF), 9)
    expect_match(res$designInterp$content, "**Result:**", fixed = TRUE)
    expect_match(res$decision$content, "Estimate the model")
    expect_match(res$reportCode$content, "library(ThurMod)", fixed = TRUE)
})

test_that("wrong blocks keep their row, say what to do and have no counts", {
    res <- runTfc(blocks = list(block("a1", "b1"), block("a2", "a2", "b2"), block("a3", "b3", "c3")))
    b <- res$blockTable$asDF
    expect_equal(nrow(b), 3)
    expect_match(as.character(b$status[1]), "Incomplete")
    expect_match(as.character(b$status[2]), "twice")
    expect_equal(as.numeric(b$ordered), c(NA, NA, 20))
    expect_match(res$keySummary$content, "Incomplete|without|missing|incomplete")
})

test_that("ties and missing ranks are counted and reported", {
    data <- rankedData()
    data$b1[1:4] <- 1L
    data$c1[5:6] <- NA
    b <- runTfc(data = data)$blockTable$asDF
    expect_identical(as.character(b$tied)[1], "4")
    expect_identical(as.character(b$incomplete)[1], "2")
    expect_identical(as.character(b$ordered)[1], "14")
    expect_match(runTfc(data = data)$keySummary$content, "ties", ignore.case = TRUE)
})

test_that("a statement in a block but in no trait is named", {
    traits <- threeTraits()
    traits[[1]] <- trait("Trait A", "a2", "a3")
    res <- runTfc(traits = traits, reversed = character(0))
    expect_match(res$keySummary$content, "1 (a1)", fixed = TRUE)
    expect_match(as.character(res$blockTable$asDF$status[1]), "no trait")
    expect_identical(as.character(res$blockTable$asDF$status[2:3]), rep("Correct", 2))
})

test_that("a design with problems is neither correct nor ready", {
    # A statement left out of the traits shifts the generated blocks, as in the
    # first trial of the module.
    # ES: Una afirmación fuera de los rasgos desplaza los bloques generados,
    # como en la primera prueba del módulo.
    res <- runTfc(blocks = list(block("b1", "c1", "a2"), block("b2", "c2", "a3"), block("b3", "c3")))
    status <- as.character(res$blockTable$asDF$status)
    expect_match(status[1], "Ties")
    expect_false(any(status == "Correct"))
    expect_match(res$decision$content, "not ready for estimation")
    expect_match(res$decision$content, "1, 2 and 3", fixed = TRUE)

    ready <- runTfc()
    expect_true(all(as.character(ready$blockTable$asDF$status) == "Correct"))
    expect_match(ready$decision$content, "ready for estimation")
    expect_no_match(ready$decision$content, "not ready")
})

test_that("data without rows or with empty columns do not stop the analysis", {
    expect_no_error(runTfc(data = rankedData()[0, ]))
    data <- rankedData()
    data[] <- NA_integer_
    expect_no_error(runTfc(data = data))
})

test_that("names with spaces, accents, quotes and HTML are kept and escaped", {
    names <- c("me gusta <b>", "ñandú", "it's \"x\"")
    data <- stats::setNames(data.frame(1:3, c(2, 3, 1), c(3, 1, 2)), names)
    res <- runTfc(data = data, reversed = "ñandú", blocks = list(block(names[1], names[2], names[3])),
                  traits = list(trait("Á & B", names[1]), trait("<i>", names[2]), trait("C", names[3])))
    expect_identical(gsub("\u00a0", " ", as.character(res$balance$asDF$statement)), names)
    # The code is a preformatted result, which jamovi shows as it is.
    # ES: El código es un resultado preformateado, que jamovi muestra tal cual.
    expect_match(res$reportCode$content, "me gusta <b>", fixed = TRUE)
    for (item in Filter(function(item) inherits(item, "Text"), res$items))
        expect_no_match(item$content, "me gusta <b>", fixed = TRUE)
})

test_that("both plots are drawn", {
    res <- runTfc()
    expect_false(is.null(res$blockMap$state))
    expect_false(is.null(res$pairMatrix$state))
    file <- withr::local_tempfile(fileext = ".png")
    grDevices::png(file, 700, 600)
    print(ThurstoneLab:::.tl_plot_block_map(res$blockMap$state))
    print(ThurstoneLab:::.tl_plot_pair_matrix(res$pairMatrix$state, ggplot2::theme_minimal()))
    grDevices::dev.off()
    expect_gt(file.size(file), 1000)
})

test_that("a larger linked design is drawn too", {
    ids <- function(l) sprintf("%s%02d", l, 1:20)
    traits <- list(trait("A", ids("a")), trait("B", ids("b")), trait("C", ids("c")))
    blocks <- lapply(1:20, function(i) block(ids("a")[i], ids("b")[i], ids("c")[i]))
    blocks <- c(blocks, lapply(1:10, function(i)
        block(ids("a")[2 * i - 1], ids("b")[2 * i], ids("c")[(2 * i) %% 20 + 1])))
    d <- design(traits = traits, blocks = blocks)
    expect_identical(d$type, "linked")
    layout <- ThurstoneLab:::.tl_map_layout(d$blocks, d$usable)
    expect_false(anyNA(unlist(layout, use.names = FALSE)[1:2]))
})

test_that("the report follows the language: Spanish", {
    withr::local_envvar(LANGUAGE = "es")
    res <- runTfc()
    expect_match(res$keySummary$content, "**Hallazgos**", fixed = TRUE)
    expect_match(res$decision$content, "**Qué hacer:**", fixed = TRUE)
    expect_true("Afirmaciones" %in% as.character(res$design$asDF$element))
})

test_that("the bundled example is read as declared in its names", {
    file <- system.file("data", "thurstonelab_blocks3.csv", package = "ThurstoneLab")
    if (!nzchar(file)) file <- testthat::test_path("..", "..", "data", "thurstonelab_blocks3.csv")
    skip_if_not(file.exists(file))
    data <- utils::read.csv(file)
    s <- names(data)[-1]
    of <- function(l) s[grepl(paste0("_", l), s)]
    res <- runTfc(data = data, reversed = s[grepl("_r$", s)],
                  traits = list(trait("A", of("A")), trait("B", of("B")), trait("C", of("C"))),
                  blocks = lapply(1:10, function(i) block(s[3 * i - 2], s[3 * i - 1], s[3 * i])))
    expect_equal(as.numeric(res$blockTable$asDF$ordered), rep(1000, 10))
    expect_match(res$keySummary$content, "No problem was found")
})

test_that("short names do not break in the tables, and long ones can", {
    keep <- ThurstoneLab:::.tl_keep
    expect_identical(keep("Trait 1"), "Trait\u00a01")
    expect_identical(keep("Openness to every experience"), "Openness to every experience")
})
