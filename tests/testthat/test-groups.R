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
# Precision along the trait and comparison between groups.
# ES: Precisión a lo largo del rasgo y comparación entre grupos.
# -----------------------------------------------------------------------------

helper <- function(name) getFromNamespace(name, "ThurstoneLab")

# Two groups that answer the same design. The second one has other means in the
# traits and, if `change` is not 0, one statement of block 2 is more attractive.
# ES: Dos grupos que responden el mismo diseño. El segundo tiene otras medias en
# los rasgos y, si `change` no es 0, una afirmación del bloque 2 es más atractiva.
twoGroups <- local({
    kept <- list()
    function(change = 0, n = 600) {
        key <- paste(change, n)
        if (is.null(kept[[key]])) {
            a <- threeByThree(8, n, seed = 11)
            b <- threeByThree(8, n, seed = 11)
            withr::with_seed(12, {
                theta <- matrix(stats::rnorm(3 * n), n)
                theta[, 1] <- theta[, 1] + 0.6
                error <- matrix(stats::rnorm(24 * n), n)
            })
            utility <- vapply(1:24, function(i) a$mean[i] + (i == 4) * change +
                a$loading[i] * theta[, (i - 1) %% 3 + 1] +
                sqrt(1 - a$loading[i]^2) * error[, i], numeric(n))
            b$utility <- lapply(1:8, function(k) utility[, 3 * k - 2:0])
            kept[[key]] <<- list(sim = a, data = rbind(
                data.frame(answersAs(a, "ranks"), group = "first"),
                data.frame(answersAs(b, "ranks"), group = "second")))
        }
        kept[[key]]
    }
})
runGroups <- function(two, data = two$data, ...) {
    data$group <- factor(data$group, levels = unique(data$group))
    ThurstoneLab::tfc(data = data, declare = "text", designText = two$sim$text, format = "ranks",
                      answers = setdiff(names(data), "group"), group = "group", estimate = TRUE,
                      ...)
}

test_that("the information is the one of the numerical second derivatives", {
    sim <- threeByThree(4, 50)
    parsed <- helper(".tl_read_text")(sim$text)
    design <- helper(".tl_design")(parsed$traits, parsed$blocks, size = 3)
    data <- answersAs(sim, "ranks")
    input <- helper(".tl_model_input")(design, helper(".tl_answers")(
        design, data, names(data), "ranks", FALSE))
    pars <- list(loading = sim$loading, unique = 1 - sim$loading^2, trait = input$trait,
                 threshold = sim$mean[input$pairs$second] - sim$mean[input$pairs$first])
    at <- c(0.4, -1, 0.7)
    # Expected value over the six answers to each block.
    # ES: Valor esperado sobre las seis respuestas a cada bloque.
    orders <- helper(".tl_orders")(3)$y
    y <- do.call(cbind, rep(list(orders), 4))
    log_p <- function(theta) vapply(1:4, function(b) {
        only <- y
        only[, -(3 * b - 2:0)] <- NA
        helper(".tl_posterior")(matrix(theta, 6, 3, byrow = TRUE), helper(".tl_order_terms")(
            only, input$blocks, pars), diag(1e-12, 3))$value
    }, numeric(6))
    h <- 1e-3
    expected <- outer(1:3, 1:3, Vectorize(function(j, k) {
        e <- function(i) replace(numeric(3), i, h)
        second <- (log_p(at + e(j) + e(k)) - log_p(at + e(j) - e(k)) -
                       log_p(at - e(j) + e(k)) + log_p(at - e(j) - e(k))) / (4 * h^2)
        -sum(exp(log_p(at)) * second)
    }))
    found <- helper(".tl_information")(matrix(at, 1), input, pars)[1, , ]
    expect_equal(found, expected, tolerance = 1e-3)
    # Marking only the best statement tells less.
    # ES: Marcar solo la mejor afirmación dice menos.
    input$partial <- TRUE
    input$format <- "best"
    less <- helper(".tl_information")(matrix(at, 1), input, pars)[1, , ]
    expect_true(all(diag(less) < diag(found)))
})

test_that("the precision along the trait agrees with the errors of the persons", {
    res <- runText(complete(), "ranks", estimate = TRUE)
    state <- res$fit$state
    for (k in 1:3) for (level in c(-1, 0, 1)) {
        near <- abs(state$scores$score[, k] - level) < 0.25
        curve <- state$curve$se[state$curve$trait == state$traits[k] & state$curve$level == level]
        expect_equal(curve, sqrt(mean(state$scores$se[near, k]^2)), tolerance = 0.06)
    }
    table <- res$precisionTable$asDF
    expect_equal(nrow(table), 3)
    drawn <- res$curvePlot$state$curve
    expect_lte(max(drawn$level), max(state$scores$score))
    expect_match(res$precisionInterp$content, "**Result:**", fixed = TRUE)
    expect_equal(helper(".tl_precise_range")(-2:2, c(0.6, 0.5, 0.4, 0.5, 0.6)), c(-1, 1))
    expect_null(helper(".tl_precise_range")(-2:2, rep(0.6, 5)))
})

test_that("groups that only differ in the traits show no block that works differently", {
    res <- runGroups(twoGroups())
    expect_null(noticesOf(res))
    one <- res$groupFit$state$comparisons$second
    expect_length(one$flagged, 0)
    expect_true(all(one$levels$p > 0.01))
    expect_lt(abs(one$impact$difference[1] - 0.6), 0.25)
    expect_lt(max(abs(one$impact$difference[-1])), 0.25)
    expect_equal(one$impact, one$impact_all)
    expect_match(res$keySummary$content, "no block works clearly differently")
    # What the comparison takes from all the persons is declared.
    # ES: Lo que la comparación toma de todas las personas se declara.
    expect_no_match(res$methods$content, "free baseline")
    expect_match(res$methods$content, "started from the solution of all the persons")
    expect_no_match(res$methods$content, "pairs of groups")
    # Without the intercepts, the means of the traits would have no single solution.
    # ES: Sin los interceptos, las medias de los rasgos no tendrían solución única.
    expect_match(res$reportCode$content, "\"intercepts\"", fixed = TRUE)
    expect_equal(nrow(res$dif$asDF), 8)
})

test_that("a block that works differently is found and left out of the differences", {
    res <- runGroups(twoGroups(0.9))
    one <- res$groupFit$state$comparisons$second
    expect_equal(one$flagged, 2)
    review <- as.character(res$dif$asDF$review)
    expect_equal(review[2], "Thresholds")
    expect_true(all(is.na(review[-2]) | review[-2] == ""))
    expect_lt(one$levels$p[2], 0.01)
    expect_lt(abs(one$impact$difference[1] - 0.6), 0.25)
    size <- one$size[one$size$block == 2, ]
    expect_gt(min(size$difference[size$first == "q4"]), 0.10)
    expect_match(res$difInterp$content, "choose differently: 2\\.")
    # The saved scores include the block: the first page and the decision say so.
    # ES: Las puntuaciones guardadas incluyen el bloque: lo dicen la primera página
    # y la decisión.
    expect_match(res$keySummary$content, "work differently between groups: 2\\.")
    expect_match(res$decision$content, "work differently \\(2\\)")
})

test_that("the comparison does not depend on the statement that fixes the scale", {
    two <- twoGroups()
    res <- runGroups(two)
    parsed <- helper(".tl_read_text")(two$sim$text)
    turned <- lapply(parsed$blocks, rev)
    parsed$blocks <- turned
    design <- helper(".tl_design")(parsed$traits, turned, size = 3)
    data <- two$data[, as.vector(vapply(1:8, function(b) 3 * b - 0:2, numeric(3)))]
    input <- helper(".tl_model_input")(design, helper(".tl_answers")(
        design, data, names(data), "ranks", FALSE))
    values <- lapply(split(1:1200, two$data$group), function(rows) {
        own <- input
        own$used <- rows
        helper(".tl_group_values")(helper(".tl_fit_model")(own), own)
    })
    again <- helper(".tl_compare_groups")(values[[1]], values[[2]], input)
    one <- res$groupFit$state$comparisons$second
    expect_equal(again$impact$difference, one$impact$difference, tolerance = 0.02)
    expect_equal(again$blocks$chisq_loading, one$blocks$chisq_loading, tolerance = 0.05)
    expect_equal(again$blocks$chisq_threshold, one$blocks$chisq_threshold, tolerance = 0.05)
})

test_that("groups that cannot be compared are explained", {
    two <- twoGroups()
    few <- rbind(two$data[1:700, ], data.frame(two$data[701:750, -25], group = "third"))
    res <- runGroups(two, few)
    expect_match(noticesOf(res)[1], "It has 100 persons")
    expect_match(paste(noticesOf(res), collapse = " "), "Group third")
    expect_length(res$groupFit$state$comparisons, 0)
    expect_false(res$dif$visible)
    alone <- two$data
    alone$group <- "all"
    expect_match(noticesOf(runGroups(two, alone)), "a single group")
    # Without a group nothing changes.
    # ES: Sin grupo no cambia nada.
    none <- runText(complete(), "ranks", estimate = TRUE)
    expect_false(none$groupFit$visible)
    expect_no_match(none$keySummary$content, "compared with")
})

test_that("the methods paragraph names only the groups that were compared", {
    two <- twoGroups()
    three <- rbind(two$data, data.frame(two$data[1:100, -25], group = "third"))
    res <- runGroups(two, three)
    expect_length(res$groupFit$state$comparisons, 1)
    expect_match(noticesOf(res)[1], "Group third")
    expect_match(res$methods$content, "The groups [^<]* were compared")
    expect_no_match(res$methods$content, "third")
})

test_that("with several pairs of groups, Holm's adjustment covers them all", {
    two <- twoGroups(0.9)
    # The third group repeats the persons of the first one: nothing can differ.
    # ES: El tercer grupo repite las personas del primero: nada puede diferir.
    three <- rbind(two$data, data.frame(two$data[1:600, -25], group = "third"))
    res <- runGroups(two, three)
    found <- res$groupFit$state$comparisons
    expect_named(found, c("second", "third"))
    expect_equal(found$second$flagged, 2)
    expect_length(found$third$flagged, 0)
    p <- unlist(lapply(found, function(one) c(one$blocks$p_loading, one$blocks$p_threshold)))
    adjusted <- unlist(lapply(found, function(one)
        c(one$blocks$adj_loading, one$blocks$adj_threshold)))
    expect_equal(adjusted, stats::p.adjust(p, "holm"))
    expect_match(res$methods$content, "covered the 2 pairs of groups")
})

test_that("a pair that cannot be tested leaves the others as they were", {
    two <- twoGroups(0.9)
    parsed <- helper(".tl_read_text")(two$sim$text)
    design <- helper(".tl_design")(parsed$traits, parsed$blocks, size = 3)
    data <- two$data[-25]
    input <- helper(".tl_model_input")(design, helper(".tl_answers")(
        design, data, names(data), "ranks", FALSE))
    values <- lapply(split(1:1200, two$data$group), function(rows) {
        own <- input
        own$used <- rows
        helper(".tl_group_values")(helper(".tl_fit_model")(own), own)
    })
    broken <- values$second
    broken$value[] <- NA
    found <- helper(".tl_find_dif")(values$first, list(a = broken, b = values$second), input)
    expect_s3_class(found$a, "error")
    alone <- helper(".tl_find_dif")(values$first, list(b = values$second), input)
    expect_equal(found$b, alone$b)
    expect_error(helper(".tl_compare_groups")(values$first, broken, input, dif = found$a))
})

test_that("a unique variance kept above zero in a group is always named", {
    # q2 has almost no error of its own: its variance falls below zero in every
    # sample or only in one group, depending on the persons.
    # ES: q2 casi no tiene error propio: su varianza cae por debajo de cero en toda la
    # muestra o solo en un grupo, según las personas.
    loading <- c(0.7, 0.98, 0.7, 0.7, -0.6, 0.7, -0.7, 0.7, 0.6, 0.7, 0.7, -0.7, 0.6, 0.8, 0.7)
    halves <- function(seed) {
        sim <- simulateBlocks(matrix(1:15, ncol = 3, byrow = TRUE), rep_len(1:3, 15), loading,
                              n = 800, seed = seed)
        runGroups(list(sim = sim), data.frame(answersAs(sim, "ranks"),
                                              group = rep(c("one", "two"), each = 400)))
    }
    res <- halves(4)
    fits <- res$groupFit$state$fits
    expect_length(res$groupFit$state$held, 0)
    expect_identical(fits$one$held, "q2")
    expect_match(res$keySummary$content, "Group one\\. The unique variance of these statements")
    expect_no_match(res$methods$content, "favors invariance")

    res <- halves(2)
    expect_identical(res$groupFit$state$held, "q2")
    expect_match(res$keySummary$content, "and so did every group: q2")
    expect_match(res$methods$content, "favors invariance in these statements: q2")
})

test_that("persons without a group are only left out of the comparison", {
    two <- twoGroups()
    two$data$group[1:30] <- NA
    res <- runGroups(two)
    expect_equal(res$fit$state$n, 1200)
    expect_equal(res$groupFit$state$without, 30)
    expect_equal(as.integer(res$groupFit$asDF$n), c(570, 600))
})

test_that("the plots of the comparison are drawn and explained", {
    res <- runGroups(twoGroups(0.9))
    file <- withr::local_tempfile(fileext = ".png")
    for (name in c("curve", "impact", "dif")) {
        image <- res[[paste0(name, "Plot")]]
        guide <- res[[paste0(name, "PlotGuide")]]
        expect_true(guide$visible, info = name)
        expect_match(guide$content, "Warning sign", info = name)
        grDevices::png(file, 700, 600)
        expect_no_warning(print(helper(paste0(".tl_plot_", name))(
            image$state, ggplot2::theme_minimal(), NULL)))
        grDevices::dev.off()
    }
})
