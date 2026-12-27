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
# Limits of size, and stopping a calculation that is running.
# ES: Topes de tamaño, y detener un cálculo en marcha.
# -----------------------------------------------------------------------------

helper <- function(name) getFromNamespace(name, "ThurstoneLab")

test_that("a design above the limit is shown and explained, not estimated", {
    sim <- threeByThree(31, 200)
    res <- runText(sim, "ranks", estimate = TRUE)
    expect_match(noticesOf(res), "93 comparisons and the module estimates up to 90")
    expect_match(res$keySummary$content, "93 comparisons and the module estimates up to 90")
    expect_true(res$design$visible)
    expect_equal(designValue(res, "Comparisons"), 93)
    expect_true(res$choices$visible)
    expect_false(res$loadings$visible)
    expect_false(res$scores$visible)
    # The code to estimate it in R is given.
    # ES: Se da el código para estimarlo en R.
    expect_match(res$reportCode$content, "lavaan(", fixed = TRUE)
    # When the answers leave comparisons unknown, the limit is lower.
    # ES: Si las respuestas dejan comparaciones sin conocer, el tope es menor.
    res <- runText(threeByThree(21, 200), "best", estimate = TRUE)
    expect_match(noticesOf(res), "63 comparisons and the module estimates up to 60")
    expect_no_match(res$reportCode$content, "lavaan(", fixed = TRUE)
})

test_that("the limit itself is allowed, and the simulation keeps its own", {
    problem <- helper(".tl_estimation_problem")
    sim <- threeByThree(30, 200)
    parsed <- helper(".tl_read_text")(sim$text)
    design <- helper(".tl_design")(parsed$traits, parsed$blocks, size = 3)
    data <- answersAs(sim, "ranks")
    input <- helper(".tl_model_input")(design, helper(".tl_answers")(
        design, data, names(data), "ranks", FALSE))
    expect_null(problem(design, input, FALSE, helper(".tl_limits")$comparisons))
    expect_equal(problem(design, input, FALSE, 89), list(code = "too_large", n = 90L, max = 89))
    expect_null(problem(design, input, FALSE))
})

test_that("too many groups for the design leave the model and say how many are possible", {
    sim <- threeByThree(8, 700)
    data <- data.frame(answersAs(sim, "ranks"), group = factor(rep_len(letters[1:4], 700)))
    testthat::local_mocked_bindings(
        .tl_limits = utils::modifyList(helper(".tl_limits"), list(grouped = 72)),
        .package = "ThurstoneLab")
    run <- function(data) ThurstoneLab::tfc(
        data = data, declare = "text", designText = sim$text, format = "ranks",
        answers = setdiff(names(data), "group"), group = "group", estimate = TRUE)
    res <- run(data)
    expect_match(noticesOf(res), "24 comparisons and the variable 4 groups.*up to 3 groups")
    expect_true(res$scores$visible)
    expect_false(res$groupFit$visible)
    # Three groups are within the limit: what stops them is their size.
    # ES: Tres grupos están dentro del tope: lo que los detiene es su tamaño.
    data$group <- factor(rep(letters[1:3], c(500, 100, 100)))
    expect_match(noticesOf(run(data))[1], "at least 200")
})

test_that("too many persons keep the model and leave the scores out", {
    testthat::local_mocked_bindings(
        .tl_limits = utils::modifyList(helper(".tl_limits"), list(persons = 500)),
        .package = "ThurstoneLab")
    res <- runText(complete(), "ranks", estimate = TRUE, showPrecision = TRUE,
                   showPrecisionCurve = TRUE, showClassical = TRUE, person = 1)
    expect_match(noticesOf(res), "700 persons .* scores up to 500")
    expect_true(res$loadings$visible)
    expect_match(res$loadingsInterp$content, "**", fixed = TRUE)
    for (name in c("scores", "scorePlot", "precisionTable", "classicalPlot", "profilePlot"))
        expect_false(res[[name]]$visible)
    expect_match(res$methods$content, "Trait scores were not computed")
    expect_match(res$keySummary$content, "scores were not computed")
    expect_match(res$decision$content, "too many for the module to compute their scores")
    expect_no_match(res$decision$content, "no usable solution")
})

# An analysis whose run is stopped, as jamovi does, once `count()` reaches `at`.
# ES: Un análisis cuya ejecución se detiene, como hace jamovi, cuando `count()` llega a
# `at`.
stopped <- function(data, count, at, ...) {
    analysis <- ThurstoneLab:::tfcClass$new(
        options = ThurstoneLab:::tfcOptions$new(declare = "text", estimate = TRUE, ...), data = data)
    # Out of jamovi there is nobody to send the results to.
    # ES: Fuera de jamovi no hay a quién enviar los resultados.
    inside <- analysis$.__enclos_env__$private
    ask <- inside$.checkpoint
    unlockBinding(".checkpoint", inside)
    inside$.checkpoint <- function(flush = TRUE) ask(FALSE)
    analysis$.setCheckpoint(function(results) if (count() >= at) "restart")
    list(finished = analysis$run(noThrow = TRUE), results = analysis$results)
}

test_that("the imputation can be stopped at any completion", {
    sim <- threeByThree(8, 800)
    data <- answersAs(sim, "best")
    original <- helper(".tl_complete")
    # In the first steps and inside a round: the first 51 completions come before it.
    # ES: En los primeros pasos y dentro de una ronda: antes van las 51 primeras
    # compleciones.
    for (at in c(7, 60)) {
        done <- 0
        testthat::local_mocked_bindings(.tl_complete = function(...) {
            done <<- done + 1
            original(...)
        }, .package = "ThurstoneLab")
        run <- stopped(data, function() done, at, designText = sim$text, format = "best",
                       answers = names(data))
        expect_false(run$finished)
        expect_equal(done, at)
        expect_null(run$results$fit$state)
    }
})

test_that("the search for blocks that work differently can be stopped at any block", {
    sim <- threeByThree(8, 800)
    data <- data.frame(answersAs(sim, "ranks"), group = factor(rep(c("one", "two"), 400)))
    original <- helper(".tl_block_dif")
    done <- 0
    testthat::local_mocked_bindings(.tl_block_dif = function(...) {
        done <<- done + 1
        original(...)
    }, .package = "ThurstoneLab")
    run <- stopped(data, function() done, 3, designText = sim$text, format = "ranks",
                   answers = setdiff(names(data), "group"), group = "group")
    expect_false(run$finished)
    expect_equal(done, 3)
    expect_null(run$results$groupFit$state)
})
