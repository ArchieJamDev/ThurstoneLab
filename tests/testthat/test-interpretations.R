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
# The applied interpretations say what the numbers support, whatever they are.
# ES: Las interpretaciones aplicadas dicen lo que los números permiten, sean los
# que sean.
# -----------------------------------------------------------------------------

helper <- function(name) getFromNamespace(name, "ThurstoneLab")
self <- list(options = list(translate = function(text, n = 1) text))
say <- function(name, ...) lapply(helper(paste0(".tl_say_", name))(self, ...), paste, collapse = " ")

# A model of two traits whose scores have the reliability asked for.
# ES: Un modelo de dos rasgos cuyas puntuaciones tienen la fiabilidad pedida.
modelWith <- function(se, cfi = 0.99, flagged = NULL, std = c(0.7, -0.6, 0.5, 0.8)) {
    withr::local_seed(4)
    n <- 400
    score <- sapply(se, function(s) as.numeric(scale(stats::rnorm(n))) * sqrt(1 - s^2))
    comparisons <- if (!is.null(flagged))
        list(second = list(flagged = flagged, too_many = FALSE))
    list(traits = c("A", "B"), n = n, n_free = 20,
         fit = list(df = 10, chisq = 12, p = 0.3, cfi = cfi, rmsea = 0.01, lower = 0,
                    upper = 0.03, srmr = 0.03),
         scores = list(score = score, se = matrix(rep(se, each = n), n)),
         loadings = data.frame(statement = c("a", "b", "c", "d"), trait = c("A", "A", "B", "B"),
                               direction = sign(std), se = 0.1, std = std, std_se = 0.1,
                               lower = std - 0.2, upper = std + 0.2),
         groups = list(reference = "first", comparisons = comparisons))
}

test_that("two persons are told apart with the error of a difference", {
    # 1.96 * sqrt(2) * 0.5 = 1.386
    said <- say("scores", modelWith(c(0.5, 0.6)), TRUE)
    expect_match(said$meaning, "1.4 (A) and 1.7 (B)", fixed = TRUE)
    expect_match(said$error, "2.8", fixed = TRUE)
    expect_match(said$todo, "B", fixed = TRUE)
})

test_that("the decision gives every reason, the most important first", {
    said <- say("decision", modelWith(c(0.5, 0.6), flagged = 2), usable = c(1, 3), TRUE,
                wide = 4, extreme = TRUE)
    # Block 2 of the estimated ones is block 3 of the panel.
    # ES: El bloque 2 de los estimados es el bloque 3 del panel.
    expect_match(said$not_yet, "work differently \\(3\\).*0.64 \\(B\\).*external norms")
    expect_match(said$steps, "3\\..*B.*4\\..*independent sample")
    good <- say("decision", modelWith(c(0.3, 0.3)), usable = 1:3, TRUE, NULL, FALSE)
    expect_no_match(good$not_yet, "work differently|reliability")
    expect_match(good$not_yet, "external norms")
    poor <- say("decision", modelWith(c(0.3, 0.3), cfi = 0.80), usable = 1:3, TRUE, NULL, FALSE)
    expect_false(identical(poor$defensible, good$defensible))
})

test_that("declared desirability is set against the choices", {
    points <- data.frame(block = 1, statement = c("a", "b", "c"), value = c(5, 3, 1))
    found <- list(points = points, range = data.frame(block = 1, range = 4, wide = TRUE))
    choices <- data.frame(block = 1, a = c("a", "a", "b"), b = c("b", "c", "c"),
                          p = c(0.23, 0.40, 0.70))
    said <- say("desirability", found, 1, choices)
    expect_match(said$choices, "23% against b and 40% against c", fixed = TRUE)
    # The most desirable statement may also be the second of a comparison.
    # ES: La más deseable también puede ser la segunda de una comparación.
    found$points$value <- c(1, 3, 5)
    expect_match(say("desirability", found, 1, choices)$choices, "60% against a and 30% against b",
                 fixed = TRUE)
    expect_null(helper(".tl_top_choices")(points, NULL))
    points$value <- c(5, 5, 1)
    expect_null(helper(".tl_top_choices")(points, choices))
})

test_that("models are compared with the declared rule", {
    fit <- function(cfi, rmsea) list(cfi = cfi, rmsea = rmsea)
    verdict <- helper(".tl_verdict")
    expect_equal(verdict("lmean", fit(0.985, 0.02), fit(0.99, 0.02)), "same")
    expect_equal(verdict("lmean", fit(0.95, 0.02), fit(0.99, 0.02)), "worse")
    expect_equal(verdict("lmean", fit(0.99, 0.02), fit(0.95, 0.02)), "better")
    expect_equal(verdict("uc", fit(0.99, 0.02), fit(0.95, 0.02)), "equivalent")
    expect_equal(verdict("lmean", NULL, fit(0.95, 0.02)), "unknown")
})

test_that("a statement against its direction and a poor fit are not called good", {
    turned <- modelWith(c(0.5, 0.5))
    turned$loadings$direction[1] <- -1
    expect_match(say("loadings", turned$loadings)$result, "a")
    expect_no_match(say("loadings", turned$loadings)$result, "All 4")
    expect_match(say("loadings", modelWith(c(0.5, 0.5))$loadings)$result, "All 4")
    poor <- modelWith(c(0.5, 0.5), cfi = 0.80)
    expect_false(identical(say("fit", poor)$meaning, say("fit", turned)$meaning))
})

test_that("statements of equal desirability do not hide each other in the plot", {
    points <- data.frame(block = rep(c(2, 5), c(3, 4)), statement = paste0("s", 1:7),
                         value = c(3, 3, 3, 1, 4, 4, 2), trait = c("A", "B", "C", "A", "B", "C", "A"))
    plot <- helper(".tl_plot_desirability")(list(
        points = points, wide = 5, traits = c("A", "B", "C"),
        labels = list(x = "x", y = "y", trait = "t")), ggplot2::theme_minimal())
    drawn <- ggplot2::layer_data(plot, 3)
    expect_equal(nrow(drawn), 7)
    expect_gt(min(diff(sort(drawn$y))), 0.15)
    band <- ggplot2::layer_data(plot, 2)
    expect_equal(band$xmax - band$xmin, c(0, 3))
    expect_false(band$fill[1] == band$fill[2])
})
