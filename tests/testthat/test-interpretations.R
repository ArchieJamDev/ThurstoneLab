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
    expect_match(helper(".tl_help")(self, "Scores", "scores"), "2.8", fixed = TRUE)
    expect_match(said$todo, "B", fixed = TRUE)
})

test_that("the decision gives every reason, the most important first", {
    said <- say("decision", modelWith(c(0.5, 0.6), flagged = 2), usable = c(1, 3), TRUE,
                wide = 4, extreme = TRUE)
    # Block 2 of the estimated ones is block 3 of the panel.
    # ES: El bloque 2 de los estimados es el bloque 3 del panel.
    expect_match(said$not_yet, "work differently \\(3\\).*0.64 \\(B\\).*external norms")
    expect_match(said$steps, "3\\..*B.*4\\..*another sample")
    good <- say("decision", modelWith(c(0.3, 0.3)), usable = 1:3, TRUE, NULL, FALSE)
    expect_no_match(good$not_yet, "work differently|reliability")
    expect_match(good$not_yet, "400 persons are not external norms")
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
    expect_match(say("fit", poor)$detail, "CFI is 0.150 below", fixed = TRUE)
    expect_match(say("loadings", turned$loadings)$todo, "coding of a", fixed = TRUE)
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

test_that("the design is read from its comparisons", {
    said <- say("design", design(), TRUE)
    expect_match(said$result, "Trait A with Trait B, 3 (0 of opposite direction)", fixed = TRUE)
    expect_match(said$meaning, "None of the 9 comparisons")
    # `a1` reverse-keyed: two comparisons of opposite direction, none in B - C.
    # ES: `a1` inversa: dos comparaciones de dirección opuesta, ninguna en B - C.
    said <- say("design", design(reversed = "a1"), TRUE)
    expect_match(said$meaning, "2 of the 9")
    expect_match(said$todo, "above all in Trait B – Trait C, which")
    one <- helper(".tl_design")(keyed(threeTraits()[1], character(0)),
                                list(block("a1", "a2", "a3")))
    expect_no_error(say("design", one, TRUE))
})

test_that("a profile only names the differences beyond the error", {
    said <- say("profile", 7, c("A", "B", "C"), c(1.5, -0.2, -1.4), c(0.5, 0.5, 0.5), c(0.9, 0.4, 0.1))
    expect_match(said$result, "Row 7: A, 1.50 (from 0.52 to 2.48), above 90% of the sample", fixed = TRUE)
    expect_match(said$detail, "above the mean: A. Clearly below it: C.", fixed = TRUE)
    # 1.96 * sqrt(0.5) = 1.386: A - B and A - C, not B - C.
    expect_match(said$meaning, "A higher than B; A higher than C.", fixed = TRUE)
    flat <- say("profile", 7, c("A", "B"), c(0.2, -0.2), c(0.5, 0.5), c(0.6, 0.4))
    expect_match(flat$meaning, "No difference")
    expect_match(flat$detail, "None of its traits")
})

test_that("the group that chooses a statement more often is named", {
    one <- list(flagged = 1, levels = data.frame(level = c("loadings", "thresholds"), p = c(0.5, 0.001)),
                blocks = data.frame(block = 1:2, adj_loading = 1, adj_threshold = c(0.001, 1)),
                size = data.frame(block = c(1, 1, 2), first = c("a", "a", "c"), second = c("b", "d", "e"),
                                  difference = c(-0.2, 0.05, 0.3), size = c(0.2, 0.05, 0.3)))
    groups <- list(pair = "Two compared with One", level = "Two", reference = "One")
    expect_match(say("dif", one, groups, c(5, 6), 300)$detail,
                 "In block 5, with the same traits, persons of Two prefer b to a 20 points", fixed = TRUE)
    one <- list(too_many = FALSE, flagged = integer(0),
                impact = data.frame(trait = c("A", "B"), difference = c(-0.6, 0.1), lower = c(-0.8, -0.1),
                                    upper = c(-0.4, 0.3), p = c(0.001, 0.4), sd = c(1.5, 1), sd_se = 0.1))
    one$impact_all <- one$impact
    said <- say("impact", one, groups)
    expect_match(said$result, "A, 0.60 lower (from 0.40 to 0.80)", fixed = TRUE)
    expect_match(said$detail, "B: the intervals.*0.30.*In A, the scores of Two are more spread out")
})

test_that("help is fixed text and the interpretations depend on the data", {
    # A sentence of the interpretations either holds values or is one of these,
    # chosen by the results.
    # ES: Una oración de las interpretaciones tiene valores o es una de las que
    # eligen los resultados; las ayudas nunca tienen valores.
    source <- paste(deparse(helper(".tl_help_text"), width.cutoff = 500), collapse = " ")
    texts <- regmatches(source, gregexpr('\\.\\("([^"\\\\]|\\\\.)*"\\)', source))[[1]]
    expect_gt(length(texts), 100)
    expect_length(grep("%[-.0-9]*[dsf]", texts, value = TRUE), 0)
})

test_that("a comparison of designs says only what its table shows", {
    designs <- data.frame(
        name = c("15 of 2", "29 of 2, linked", "10 of 3", "15 of 3, linked", "8 of 4"),
        size = c(2, 2, 3, 3, 4), own = FALSE, linked = c(FALSE, TRUE, FALSE, TRUE, FALSE),
        opposite = 5, minutes = c(2.50, 4.83, 2.83, 4.25, 3.47),
        reliability = c(0.621, 0.719, 0.735, 0.788, 0.803),
        needed = c(3.57, 4.41, 2.38, 2.67, 1.98))
    about <- function(d) say("designs", d, 0.70, c(10, 17, 26), 30)
    # 10 blocks of 3 have more reliability per minute than 8 of 4.
    # ES: 10 bloques de 3 dan más fiabilidad por minuto que 8 de 4.
    said <- about(designs)
    expect_match(said$result, "fewest minutes for a reliability of 0.70 is 8 of 4: 2.0 minutes")
    expect_match(said$result, "takes 3.5 minutes and reaches 0.80")
    expect_match(said$detail, "reliability, from +0.05 to +0.10", fixed = TRUE)
    expect_match(said$meaning, "In every block size compared, the linked design needs more")
    designs$needed[2] <- 3
    expect_match(about(designs)$meaning, "only in some block sizes: 29 of 2, linked.", fixed = TRUE)
    designs$needed[4] <- 2
    expect_match(about(designs)$meaning, "the linked design needs fewer")
})

test_that("fewer blocks are suggested next to the reliability of now", {
    design <- list(blocks = matrix("", 10, 3), pairs = data.frame(first = 1, second = 2))
    testthat::local_mocked_bindings(.tl_directions = function(...) c(opposite = 20),
                                    .package = "ThurstoneLab")
    reach <- c(A = 0.714, B = 0.760, C = 0.732)
    said <- say("reach", design, reach, 0.70, list(blocks = 9L, reliability = 0.737), TRUE)
    expect_match(said$todo, "average of 0.74 with them and of 0.74 with the 10 of now")
    # What is shown as 0.70 is not said to be below 0.70.
    # ES: De lo que se muestra como 0.70 no se dice que esté por debajo de 0.70.
    said <- say("reach", design, reach - 0.036, 0.70, NULL, FALSE)
    expect_match(said$meaning, "The average reaches the target")
})
