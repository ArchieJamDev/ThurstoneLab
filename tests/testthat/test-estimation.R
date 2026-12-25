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
# Estimation and scores. The solution of a data set with known parameters must
# recover them, and every condition that spoils an estimation must be named
# instead of giving numbers.
# ES: Estimación y puntuaciones. La solución de unos datos con parámetros
# conocidos debe recuperarlos, y toda condición que estropea una estimación debe
# nombrarse en lugar de dar números.
# -----------------------------------------------------------------------------

# Six blocks, two traits correlated .4, two statements of the same trait in some
# comparisons, and one or two reverse-keyed statements per block.
# ES: Seis bloques, dos rasgos con correlación 0,4, dos afirmaciones del mismo
# rasgo en algunas comparaciones y una o dos inversas por bloque.
simulated <- local({
    value <- NULL
    function() {
        if (!is.null(value))
            return(value)
        withr::local_seed(2026)
        n <- 800
        trait_no <- rep(c(1, 2, 2, 1, 1, 2, 1, 2, 1), 2)
        direction <- rep(c(1, -1, 1, 1, -1, 1, -1, 1, 1), 2)
        loading <- stats::runif(18, 0.55, 0.85) * direction
        theta <- matrix(stats::rnorm(2 * n), n) %*% chol(matrix(c(1, 0.4, 0.4, 1), 2))
        utility <- vapply(1:18, function(i) stats::runif(1, -0.5, 0.5) +
            loading[i] * theta[, trait_no[i]] + sqrt(1 - loading[i]^2) * stats::rnorm(n),
            numeric(n))
        ranks <- do.call(cbind, lapply(1:6, function(b)
            t(apply(-utility[, 3 * b - 2:0], 1, rank))))
        names <- paste0("q", 1:18)
        colnames(ranks) <- names
        value <<- list(
            data = as.data.frame(ranks), theta = theta, loading = loading,
            traits = list(trait("Alpha", names[trait_no == 1]), trait("Beta", names[trait_no == 2])),
            reversed = names[direction < 0],
            blocks = lapply(1:6, function(b) block(names[3 * b - 2], names[3 * b - 1], names[3 * b])))
        value
    }
})

runModel <- function(data = simulated()$data, reversed = simulated()$reversed,
                     blocks = simulated()$blocks, traits = simulated()$traits, ...)
    runTfc(data = data, traits = traits, reversed = reversed, blocks = blocks, estimate = TRUE, ...)

notices <- function(res) unlist(lapply(res$items, function(item)
    if (inherits(item, "Notice")) item$content))

test_that("the estimation recovers the loadings, the correlation and the scores", {
    s <- simulated()
    res <- runModel()
    expect_null(notices(res))
    l <- res$loadings$asDF
    expect_identical(as.character(l$statement), names(s$data))
    expect_lt(max(abs(l$std - s$loading)), 0.2)
    expect_gt(stats::cor(l$std, s$loading), 0.98)
    expect_equal(res$correlations$asDF$r, 0.4, tolerance = 0.3)
    expect_match(res$interpretation$content, "The strongest one is between Alpha and Beta")
    f <- res$fit$asDF
    # 18 comparisons, 6 blocks: lavaan's degrees of freedom less one per block.
    # ES: 18 comparaciones, 6 bloques: los grados de libertad de lavaan menos uno
    # por bloque.
    expect_equal(f$df, 18 * 17 / 2 + 18 - f$free - 6)
    expect_gt(f$cfi, 0.95)
    expect_lte(f$lower, f$rmsea)
    expect_gte(f$upper, f$rmsea)

    scores <- res$fit$state$scores
    expect_gt(min(diag(stats::cor(scores$score, s$theta))), 0.75)
    inside <- colMeans(abs(scores$score - s$theta) < 1.96 * scores$se)
    expect_true(all(inside > 0.92 & inside < 0.98))
    # Reliability is the squared correlation with the true trait.
    # ES: La fiabilidad es la correlación al cuadrado con el rasgo verdadero.
    expect_equal(as.numeric(res$scores$asDF$reliability),
                 diag(stats::cor(scores$score, s$theta))^2, tolerance = 0.1)
    expect_match(res$methods$content, "800 persons answered 18 statements of 2 traits")
    expect_match(res$interpretation$content, "relative to this sample")
})

test_that("persons without a valid answer are left out and counted", {
    data <- simulated()$data
    data$q1[1:3] <- NA
    data$q5[4] <- data$q4[4]
    res <- runModel(data = data)
    expect_equal(res$fit$asDF$n, 796)
    expect_match(res$keySummary$content, "4 of 800")
    expect_equal(res$fit$state$used, 5:800)
})

test_that("a wrong direction is caught, never scored in silence", {
    s <- simulated()
    res <- runModel(reversed = setdiff(s$reversed, "q2"))
    expect_match(notices(res), "declared direction: q2", fixed = TRUE)
    expect_null(res$fit$state$scores)
    expect_false(res$scores$visible)
    expect_false(res$scorePlot$visible)
    expect_false(res$methods$visible)
    expect_true(res$loadings$visible)
})

test_that("ranks with the highest number for the first choice give the same scores", {
    s <- simulated()
    direct <- runModel()
    turned <- runModel(data = 4 - s$data, rankOrder = "highest")
    expect_equal(turned$fit$state$scores, direct$fit$state$scores)
    expect_match(turned$report$content, "x &lt;- -x", fixed = TRUE)
    # The data do not reveal a wrong coding: same fit, opposite scores. So it is
    # declared and named under the scores.
    # ES: Los datos no revelan una codificación equivocada: mismo ajuste,
    # puntuaciones opuestas. Por eso se declara y se nombra bajo las
    # puntuaciones.
    wrong <- runModel(data = 4 - s$data)
    expect_equal(wrong$fit$asDF$chisq, direct$fit$asDF$chisq, tolerance = 1e-3)
    expect_lt(max(diag(stats::cor(wrong$fit$state$scores$score, s$theta))), -0.75)
})

test_that("a trait that comes out mirrored is turned to its declared direction", {
    std <- c(-0.6, 0.5, -0.4, 0.7, 0.6)
    trait <- c(1, 1, 1, 2, 2)
    sign <- ThurstoneLab:::.tl_trait_signs(std, trait, c(1, -1, 1, 1, 1))
    expect_equal(sign, c(-1, 1))
})

test_that("each condition that prevents the estimation is explained", {
    s <- simulated()
    expect_problem <- function(res, text) {
        expect_match(notices(res), text)
        expect_true(res$fit$visible)
        expect_false(res$loadings$visible)
        expect_match(res$keySummary$content, text)
    }
    expect_problem(runModel(blocks = c(s$blocks[1:5], list(block("q16", "q17")))), "correct blocks 6")
    expect_problem(runModel(blocks = c(s$blocks, list(block("q1", "q6", "q7")))),
                   "more than one block: q1, q7 and q6")
    shifted <- lapply(1:5, function(b) block(paste0("q", 3 * b - 1), paste0("q", 3 * b),
                                             paste0("q", 3 * b + 1)))
    expect_problem(runModel(blocks = shifted), "valid answer in every block")
    constant <- s$data
    constant[c("q1", "q2", "q3")] <- list(1, 2, 3)
    expect_problem(runModel(data = constant), "q1 – q2, q1 – q3 and q2 – q3")
    expect_problem(runModel(data = s$data[1:8, ]), "Only 8 persons")
    expect_problem(runModel(data = s$data[0, ]), "no answers to read")
    expect_problem(runTfc(estimate = TRUE), "same way")
    expect_problem(runModel(traits = list(trait("A", paste0("q", 1:18)))), "correct blocks|two traits")
})

test_that("the estimation is not run unless it is asked for", {
    res <- runTfc(data = simulated()$data, traits = simulated()$traits,
                  reversed = simulated()$reversed, blocks = simulated()$blocks)
    expect_false(res$fit$visible)
    expect_match(res$interpretation$content, "tick Estimate the model")
})

test_that("unusable solutions are recognized", {
    l <- data.frame(statement = c("a", "b", "c", "d"), trait = c("A", "A", "B", "B"),
                    direction = c(1, -1, 1, 1), se = 0.1, std = c(0.6, -0.5, 0.7, 0.4),
                    std_se = 0.1, lower = c(0.4, -0.7, 0.5, 0.2), upper = c(0.8, -0.3, 0.9, 0.6),
                    unique = 1)
    r <- data.frame(first = "A", second = "B", r = 0.2)
    check <- function(l, r = 0.2) vapply(ThurstoneLab:::.tl_solution_problems(
        l, data.frame(first = "A", second = "B", r = r), matrix(c(1, r, r, 1), 2)),
        function(p) p$code, character(1))
    expect_length(check(l), 0)
    expect_identical(check(l, -0.99), "correlations")
    expect_identical(check(l, 1.2), "correlations")
    expect_identical(check(transform(l, unique = c(1, -0.1, 1, 1))), "negative_variance")
    expect_identical(check(transform(l, se = c(NA, 1, 1, 1))), "no_se")
    # Fits, but its errors are so large that anything would.
    # ES: Ajusta, pero sus errores son tan grandes que cualquier cosa ajustaría.
    expect_identical(check(transform(l, lower = c(-1, -2, 0.5, 0.2), upper = c(2, 1, 0.9, 0.6))),
                     "undetermined")
    # Against its direction, but within sampling error: a flag, not a problem.
    # ES: Contra su dirección, pero dentro del error de muestreo: una marca, no
    # un problema.
    weak <- transform(l, std = c(-0.05, -0.5, 0.7, 0.4), lower = c(-0.2, -0.7, 0.5, 0.2))
    expect_length(check(weak), 0)
    expect_identical(ThurstoneLab:::.tl_loading_flags(weak), c("contrary", "", "", ""))
})

test_that("a variance slightly below zero is kept above it and named", {
    l <- data.frame(std = c(0.6, 1, 0.5), unique = c(1, -0.05, 0.8),
                    unique_se = c(0, 0.1, 0.1))
    zero <- function(l, codes) ThurstoneLab:::.tl_near_zero(
        list(loadings = l, problems = lapply(codes, function(code) list(code = code))))
    expect_equal(zero(l, c("negative_variance", "extreme_loading")), 2)
    expect_equal(zero(transform(l, unique = c(1, 0.003, 0.8)), "extreme_loading"), 2)
    # Too negative for sampling error, or with other problems: unusable.
    # ES: Demasiado negativa para el error de muestreo, o con otros problemas: no
    # sirve.
    expect_length(zero(transform(l, unique_se = c(0, 0.01, 0.1)), "negative_variance"), 0)
    expect_length(zero(l, c("negative_variance", "correlations")), 0)

    # q1 has almost no error of its own, so its estimate can fall below zero.
    # ES: q1 casi no tiene error propio, así que su estimación puede caer por
    # debajo de cero.
    loading <- c(0.7, 0.995, 0.7, 0.7, -0.6, 0.7, -0.7, 0.7, 0.6, 0.7, 0.7, -0.7, 0.6, 0.8, 0.7)
    sim <- simulateBlocks(matrix(1:15, ncol = 3, byrow = TRUE), rep_len(1:3, 15), loading,
                          n = 400, seed = 2)
    res <- runText(sim, "ranks", estimate = TRUE)
    model <- res$fit$state
    expect_identical(model$loadings$statement[model$held], "q2")
    expect_equal(model$pars$unique[model$held], 0.05, tolerance = 1e-4)
    expect_null(noticesOf(res))
    expect_match(res$keySummary$content, "kept at 0.05")
    expect_match(res$report$content, "Unique variances kept above zero")
})

test_that("the probabilities of the six orders of a block add up to one", {
    # Thresholds that come from three means, as in the true model.
    # ES: Umbrales que vienen de tres medias, como en el modelo verdadero.
    pars <- list(loading = c(0.8, -0.6, 0.7), unique = c(1, 0.7, 1.2), trait = c(1, 2, 2),
                 threshold = -c(0.3 - -0.2, 0.3 - 0.1, -0.2 - 0.1))
    orders <- ThurstoneLab:::.tl_orders(3)$y
    theta <- matrix(rep(c(0.5, -1), each = 6), 6)
    p <- ThurstoneLab:::.tl_posterior(theta, ThurstoneLab:::.tl_order_terms(orders, t(1:3), pars),
                                      matrix(0, 2, 2))
    expect_equal(sum(exp(p$value)), 1, tolerance = 1e-10)

    # Exact derivatives against numerical ones.
    # ES: Derivadas exactas frente a numéricas.
    at <- function(shift) ThurstoneLab:::.tl_posterior(
        sweep(theta, 2, shift, `+`), ThurstoneLab:::.tl_order_terms(orders, t(1:3), pars), diag(2))
    h <- 1e-5
    expect_equal(at(c(0, 0))$gradient[, 2],
                 (at(c(0, h))$value - at(c(0, -h))$value) / (2 * h), tolerance = 1e-6)
    expect_equal(at(c(0, 0))$hessian[, 1, 2],
                 (at(c(0, h))$gradient[, 1] - at(c(0, -h))$gradient[, 1]) / (2 * h), tolerance = 1e-6)
})

test_that("the results of the model follow the language and draw both plots", {
    withr::local_envvar(LANGUAGE = "es")
    res <- runModel()
    expect_match(res$methods$content, "800 personas respondieron 18 afirmaciones")
    file <- withr::local_tempfile(fileext = ".png")
    grDevices::png(file, 700, 600)
    print(ThurstoneLab:::.tl_plot_loadings(res$loadingPlot$state, ggplot2::theme_minimal()))
    print(ThurstoneLab:::.tl_plot_scores(res$scorePlot$state, ggplot2::theme_minimal()))
    grDevices::dev.off()
    expect_gt(file.size(file), 1000)
})

test_that("only correlations distinguishable from zero are called the strongest", {
    r <- data.frame(r = c(0.30, -0.40, 0.45), lower = c(0.1, -0.6, -0.1), upper = c(0.5, -0.2, 0.9))
    expect_identical(ThurstoneLab:::.tl_strongest_correlation(r), 2L)
    expect_length(ThurstoneLab:::.tl_strongest_correlation(r[3, ]), 0)
})

# jamovi's tables and the numbers of the texts use a point in every language.
# ES: Las tablas de jamovi y los números de los textos usan el punto en todos los
# idiomas.
test_that("the Spanish texts use the decimal point of the tables", {
    path <- system.file("i18n", "es.json", package = "ThurstoneLab")
    expect_true(nzchar(path))
    es <- paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    expect_match(es, "0.95", fixed = TRUE)
    expect_no_match(es, "[0-9],[0-9]")
})
