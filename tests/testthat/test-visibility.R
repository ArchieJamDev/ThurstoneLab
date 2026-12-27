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
# What is shown depends on the options, declared in the .r.yaml files, and what
# cannot be computed is hidden with a notice.
# ES: Lo que se muestra depende de las opciones, declaradas en los .r.yaml, y lo que
# no se puede calcular se oculta con un aviso.
# -----------------------------------------------------------------------------

shownIn <- function(res) names(which(vapply(
    stats::setNames(res$items, vapply(res$items, function(item) item$name, "")),
    function(item) isTRUE(item$visible), logical(1))))

test_that("each option shows and hides its own results", {
    withr::local_seed(1)
    sim <- simulateBlocks(matrix(1:18, ncol = 3, byrow = TRUE), rep_len(1:3, 18),
                          rep_len(c(0.8, 0.7, -0.7, 0.6), 18), 400)
    plain <- shownIn(runText(sim, "ranks"))
    model <- c("fit", "loadings", "loadingPlot", "correlations", "correlationPlot", "scores",
               "scorePlot", "precisionTable", "curvePlot", "classicalPlot", "methods")
    expect_length(intersect(plain, model), 0)
    expect_true(all(c("design", "blockTable", "balance", "blockMap", "pairMatrix", "choices",
                      "choicePlot", "report", "reportCode") %in% plain))

    estimated <- shownIn(runText(sim, "ranks", estimate = TRUE))
    expect_true(all(model %in% estimated))
    optional <- c("modelsTable", "utilities", "utilityPlot", "thresholds", "residualPlot",
                  "blockResidualPlot", "precisionPlot", "contrastPlot", "profilePlot", "groupFit",
                  "invariance", "impact", "impactPlot", "dif", "difPlot", "mplus", "mplusCode",
                  "desirabilityTable", "desirabilityPlot")
    expect_length(intersect(estimated, c(optional, paste0(optional, "Guide"))), 0)

    fewer <- shownIn(runText(
        sim, "ranks", estimate = TRUE, showBalance = FALSE, showBlockMap = FALSE,
        showPairMatrix = FALSE, showChoices = FALSE, showLoadingPlot = FALSE,
        showCorrelationPlot = FALSE, showScorePlot = FALSE, showPrecisionCurve = FALSE,
        showClassical = FALSE, showMethods = FALSE, showReport = FALSE, showKeySummary = FALSE))
    off <- c("balance", "blockMap", "pairMatrix", "choices", "choicePlot", "loadingPlot",
             "correlationPlot", "scorePlot", "precisionTable", "curvePlot", "classicalPlot",
             "methods", "report", "reportCode", "keySummary")
    expect_length(intersect(fewer, c(off, paste0(off, "Guide"))), 0)
    expect_true(all(c("fit", "loadings", "scores") %in% fewer))
})

test_that("a design that cannot be estimated shows the reason and no empty results", {
    res <- runTfc(blocks = unlinkedBlocks()[1:2], estimate = TRUE, showMplus = TRUE,
                  showResiduals = TRUE, person = 1)
    shown <- shownIn(res)
    expect_true("fit" %in% shown)
    expect_length(intersect(shown, c("loadings", "loadingPlot", "scores", "scorePlot",
                                     "residualPlot", "profilePlot", "mplus", "mplusCode",
                                     "methods")), 0)
    expect_true(any(grepl("Notice", shown)))
})
