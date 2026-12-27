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
# Unknown comparisons, the other models, the plots and the designs that cannot be
# estimated.
# ES: Comparaciones desconocidas, los demás modelos, los gráficos y los diseños que
# no se pueden estimar.
# -----------------------------------------------------------------------------

test_that("unknown comparisons are completed, never left out or taken as answers", {
    sim <- threeByThree(6, 500, seed = 5)
    res <- runText(sim, "best", estimate = TRUE)
    expect_recovers(res, sim, 0.45)
    expect_match(res$methods$content, "Rubin")
    expect_true("rubin_1987" %in% res$fit$getRefs())
    expect_match(res$keySummary$content, "multiple imputation")
    # The chain is not presented as independent imputations, and its limits are told.
    # ES: La cadena no se presenta como imputaciones independientes, y se dicen sus
    # límites.
    expect_match(res$methods$content, "Successive completions are autocorrelated")
    expect_match(res$methods$content, "standardized loadings up to .949", fixed = TRUE)
    expect_match(res$methods$content, "do not include the uncertainty of the imputation")
    expect_match(res$keySummary$content, "The completions are not independent")
    model <- res$fit$state
    expect_lt(model$independent[2], model$imputations)
    expect_true(model$limited >= 0 && model$limited <= 1)
    expect_match(res$report$content, "The estimation is not included")
    # The same data give the same numbers, and the session keeps its random state.
    # ES: Los mismos datos dan los mismos números, y la sesión conserva su
    # estado aleatorio.
    withr::local_seed(9)
    before <- .Random.seed
    again <- runText(sim, "best", estimate = TRUE)
    expect_identical(.Random.seed, before)
    expect_equal(again$fit$state$scores, res$fit$state$scores)
})

test_that("the distance between independent completions is that of the chain", {
    distance <- ThurstoneLab:::.tl_chain_distance
    withr::with_seed(3, {
        white <- stats::rnorm(5000)
        # For an autoregressive chain it is (1 + r) / (1 - r).
        # ES: En una cadena autorregresiva es (1 + r) / (1 - r).
        slow <- as.vector(stats::filter(stats::rnorm(50000), 0.8, "recursive"))
    })
    expect_equal(distance(white), 1, tolerance = 0.15)
    expect_equal(distance(slow), 9, tolerance = 0.15)
    expect_identical(distance(rep(1, 100)), 1)
})

test_that("a dependent chain gives larger errors than independent imputations", {
    sim <- threeByThree(6, 500, seed = 5)
    parsed <- ThurstoneLab:::.tl_read_text(sim$text)
    design <- ThurstoneLab:::.tl_design(parsed$traits, parsed$blocks, size = 3)
    data <- answersAs(sim, "ranks")
    input <- ThurstoneLab:::.tl_model_input(design, ThurstoneLab:::.tl_answers(
        design, data, names(data), "ranks", FALSE))
    fit <- ThurstoneLab:::.tl_estimate(input, input$y, "ULSMV")
    n <- length(input$statements)
    groups <- list(item = rep(1:6, each = 3), pair = rep(1:6, each = 3))
    e <- fit$estimates
    draw <- function(shift) list(
        loading = e$est[e$kind == "loading"] + shift, unique = e$est[e$kind == "unique"],
        threshold = e$est[e$kind == "threshold"], correlation = diag(3))
    withr::with_seed(4, shift <- stats::rnorm(60, sd = 0.1))
    pool <- function(shift) ThurstoneLab:::.tl_partial_pool(
        input, list(fits = list(fit), draws = lapply(shift, draw)), groups)
    once <- pool(shift)
    # The same completions, each one five times in a row, tell nothing new.
    # ES: Las mismas compleciones, cada una cinco veces seguidas, no dicen nada nuevo.
    repeated <- pool(rep(shift, each = 5))
    at <- once$estimates$kind == "loading"
    expect_equal(repeated$estimates$se[at], once$estimates$se[at], tolerance = 0.03)
    expect_true(all(repeated$independent[at] < 100))
    expect_true(all(repeated$estimates$df[at] < 3 * once$estimates$df[at]))
})

test_that("the other models are compared with the IRT model", {
    sim <- complete()
    res <- runText(sim, "ranks", estimate = TRUE, modelLmean = TRUE, modelUc = TRUE,
                   modelSimple2 = TRUE, modelSimple3 = TRUE, modelSimple5 = TRUE)
    m <- res$modelsTable$asDF
    expect_equal(nrow(m), 6)
    # uc is the same model written in another way.
    # ES: uc es el mismo modelo escrito de otra manera.
    at <- grep("uc", m$model, fixed = TRUE)
    expect_equal(as.numeric(m$chisq[at]), as.numeric(m$chisq[1]), tolerance = 1e-3)
    # The true loadings differ, so equal loadings must fit worse.
    # ES: Las cargas verdaderas difieren, así que las iguales deben ajustar peor.
    chisq <- as.numeric(m$chisq)
    expect_true(all(chisq[!is.na(chisq)] >= chisq[1] - 1))
    expect_true(any(is.na(chisq)))
    u <- res$utilities$asDF
    expect_equal(nrow(u), 24)
    expect_true(all(as.numeric(u$mean[seq(1, 24, 3)]) == 0))
})

test_that("classical scores and the profile of a person are drawn", {
    sim <- complete()
    res <- runText(sim, "ranks", estimate = TRUE, showResiduals = TRUE, showPrecision = TRUE,
                   showContrast = TRUE, person = 5, modelLmean = TRUE,
                   desirability = paste(sim$name, seq_along(sim$name), collapse = "\n"))
    # Classical points: each comparison won gives one to the trait, or one less if
    # the statement is reverse-keyed.
    # ES: Puntos clásicos: cada comparación ganada da uno al rasgo, o uno menos si
    # la afirmación es inversa.
    expect_match(res$classicalInterp$content, "classical scoring")
    file <- withr::local_tempfile(fileext = ".png")
    plots <- c(choicePlot = "choices", desirabilityPlot = "desirability",
               correlationPlot = "correlations", utilityPlot = "utilities",
               residualPlot = "residuals", blockResidualPlot = "block_residuals",
               precisionPlot = "precision", classicalPlot = "classical",
               contrastPlot = "contrast", profilePlot = "profile")
    for (name in names(plots)) {
        state <- res[[name]]$state
        expect_false(is.null(state), info = name)
        draw <- getFromNamespace(paste0(".tl_plot_", plots[[name]]), "ThurstoneLab")
        grDevices::png(file, 700, 600)
        expect_no_warning(print(draw(state, ggplot2::theme_minimal(), NULL)))
        grDevices::dev.off()
    }
    none <- runText(sim, "ranks", estimate = TRUE, person = 5000)
    expect_null(none$profilePlot$state)
})

test_that("designs that the model cannot estimate are explained", {
    withr::with_seed(6, loading <- stats::runif(20, 0.6, 0.85) * rep(c(1, -1, 1, 1), 5))
    pairs <- simulateBlocks(matrix(1:20, ncol = 2, byrow = TRUE), rep(1:2, 10), loading, n = 100)
    expect_match(noticesOf(runText(pairs, "best", estimate = TRUE)), "only two traits")
    twice <- threeByThree(6, 100)
    twice$text <- paste0(twice$text, "\nq1, q2, q6")
    twice$utility[[7]] <- twice$utility[[1]]
    expect_match(noticesOf(runText(twice, "ranks", estimate = TRUE)),
                 "together in more than one block: q1 – q2")
    small <- threeByThree(2, 100)
    # As many parameters as correlations: estimated, but the fit says nothing.
    # ES: Tantos parámetros como correlaciones: se estima, pero el ajuste no dice
    # nada.
    small <- runText(small, "ranks", estimate = TRUE)
    expect_equal(small$fit$asDF$df, 0)
    expect_no_match(small$keySummary$content, "CFI = ")
})

# What the text says of the classical scores must be true in the data: ipsative
# only without comparisons of opposite direction.
# ES: Lo que el texto dice de las puntuaciones clásicas debe cumplirse en los
# datos: ipsativas solo sin comparaciones de dirección opuesta.
test_that("the text on the classical scores follows the direction of the statements", {
    scored <- function(sim) {
        parsed <- ThurstoneLab:::.tl_read_text(sim$text)
        design <- ThurstoneLab:::.tl_design(parsed$traits, parsed$blocks, size = sim$size)
        data <- answersAs(sim, "ranks")
        input <- ThurstoneLab:::.tl_model_input(
            design, ThurstoneLab:::.tl_answers(design, data, names(data), "ranks", FALSE))
        list(points = ThurstoneLab:::.tl_classical(input),
             directions = ThurstoneLab:::.tl_directions(design))
    }
    withr::with_seed(8, loading <- stats::runif(36, 0.55, 0.85))
    blocks <- matrix(1:36, ncol = 3, byrow = TRUE)
    mean_r <- function(x) mean(stats::cor(x)[lower.tri(diag(3))])

    same <- simulateBlocks(blocks, rep_len(1:3, 36), loading, 600, r = 0)
    s <- scored(same)
    expect_equal(s$directions, c(same = 36, opposite = 0))
    expect_equal(stats::sd(rowSums(s$points)), 0)
    expect_lt(mean_r(s$points), -0.3)

    turned <- loading * rep(c(-1, 1, 1, 1, -1, 1, 1, 1, -1), 4)
    mixed <- simulateBlocks(blocks, rep_len(1:3, 36), turned, 600, r = 0)
    s <- scored(mixed)
    expect_equal(s$directions, c(same = 12, opposite = 24))
    expect_gt(stats::sd(rowSums(s$points)), 1)
    expect_gt(mean_r(s$points), 0.2)

    res <- runText(mixed, "ranks", estimate = TRUE, showClassical = TRUE, showContrast = TRUE)
    expect_match(res$classicalInterp$content, "24 comparisons of opposite direction.*12 of the same direction")
    expect_match(res$contrastPlotGuide$content, "opposite direction push them up")
    expect_match(res$keySummary$content, "\\(T1\\), .* \\(T2\\) and .* \\(T3\\)")
})

# Every plot of the report is followed by its guide, unless they are turned off.
# ES: A cada gráfico del informe le sigue su guía, salvo que se desactiven.
test_that("every plot has its explanation", {
    sim <- threeByThree(6, 400)
    res <- runText(sim, "ranks", estimate = TRUE, modelLmean = TRUE, showChoices = TRUE,
                   showCorrelationPlot = TRUE, showResiduals = TRUE, showPrecision = TRUE,
                   showClassical = TRUE, showContrast = TRUE, person = 3,
                   desirability = paste(sim$name, seq_along(sim$name), collapse = "\n"))
    images <- Filter(function(item) inherits(item, "Image"), res$items)
    expect_length(images, 17)
    # The two plots of the groups are in test-groups.R.
    # ES: Los dos gráficos de los grupos están en test-groups.R.
    for (image in Filter(function(item) !item$name %in% c("impactPlot", "difPlot"), images)) {
        expect_true(image$visible, info = image$name)
        guide <- res[[paste0(image$name, "Guide")]]
        expect_true(guide$visible, info = image$name)
        for (point in c("Objective", "X axis", "Y axis", "Expected pattern", "Warning sign",
                        "Possible decision"))
            expect_match(guide$content, point, fixed = TRUE, info = image$name)
    }
    names <- vapply(res$items, function(item) item$name, character(1))
    for (image in images)
        expect_equal(match(paste0(image$name, "Guide"), names), match(image$name, names) + 1)

    # No paragraph or point goes without a title in bold.
    # ES: Ningún párrafo ni punto va sin un título en negrita.
    for (item in Filter(function(item) inherits(item, "Text") && item$visible, res$items)) {
        texts <- strsplit(item$content, "\n+")[[1]]
        expect_gt(length(texts), 0, label = item$name)
        expect_equal(texts[!grepl("^(- |[0-9]+[.] )?[*][*]", texts)], character(0),
                     info = item$name)
    }

    brief <- runText(sim, "ranks", estimate = TRUE, showGuides = FALSE)
    guides <- Filter(function(item) grepl("Guide$", item$name), brief$items)
    expect_false(any(vapply(guides, function(item) item$visible, logical(1))))
    for (item in c("designInterp", "fitInterp", "loadingsInterp", "scoresInterp", "decision"))
        expect_true(brief[[item]]$visible, info = item)
})

test_that("the names of the worst residuals do not overlap and stay inside the plot", {
    worst <- data.frame(x = c(0.14, 0.12, 0.55, -0.5), y = c(0.01, -0.01, 0.4, -0.3),
                        label = strrep("x", 35))
    placed <- ThurstoneLab:::.tl_place_names(worst, c(-0.6, 0.6))
    expect_true(min(diff(sort(placed$row[1:3]))) > 0.06)
    end <- placed$at + ifelse(placed$hjust == 0, 1, -1) * 0.0125 * 1.2 * 35
    expect_true(all(end >= -0.6 & end <= 0.8))
})
