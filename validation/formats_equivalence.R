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
# Every size, format, linked design and model against ThurMod and lavaan.
# ES: Todos los tamaños, los formatos, los diseños enlazados y los modelos frente a
# ThurMod y lavaan.
#
#   1. The R code of the report, run as it is, must give the loadings,
#      correlations and fit of the tables with blocks of two, three and four, in
#      every complete format, linked or not.
#   2. The other models must give the fit of fit.lavaan(), run by that same code.
#   3. The probabilities of the orders of a block of four must equal those that
#      mvtnorm gives, also for an incomplete answer.
# ES: 1: el código R del informe, ejecutado tal cual, debe dar las cargas,
#   correlaciones y ajuste de las tablas con bloques de dos, tres y cuatro, en
#   todos los formatos completos, enlazados o no. 2: los demás modelos deben dar el
#   ajuste de fit.lavaan(), ejecutado por ese mismo código. 3: las probabilidades de
#   los órdenes de un bloque de cuatro deben ser las de mvtnorm, también con una
#   respuesta incompleta.
#
# Run / Ejecutar: Rscript validation/formats_equivalence.R
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({
    library(ThurstoneLab)
    library(ThurMod)
    library(lavaan)
})
helper <- function(name) getFromNamespace(name, "ThurstoneLab")
source("tests/testthat/helper-designs.R")

mixed <- function(n, every, seed) {
    set.seed(seed)
    loading <- stats::runif(n, 0.55, 0.85)
    loading[seq_len(n) %% every == 0] <- -loading[seq_len(n) %% every == 0]
    loading
}
by_row <- function(n, size) matrix(seq_len(n), ncol = size, byrow = TRUE)
linked <- rbind(by_row(18, 3), c(1, 5, 9), c(4, 8, 12), c(7, 11, 15), c(10, 14, 18), c(13, 17, 3))
# Case II (simple2) needs linked blocks and few statements.
# ES: El caso II (simple2) necesita bloques enlazados y pocas afirmaciones.
small <- rbind(by_row(9, 3), c(1, 5, 9), c(4, 8, 3), c(7, 2, 6))

designs <- list(
    two = simulateBlocks(by_row(36, 2), rep_len(1:3, 36), mixed(36, 5, 1), 1000),
    three = simulateBlocks(by_row(24, 3), rep_len(1:3, 24), mixed(24, 5, 2), 800),
    four = simulateBlocks(by_row(20, 4), rep_len(1:4, 20), mixed(20, 3, 3), 800),
    linked = simulateBlocks(linked, rep_len(1:3, 18), mixed(18, 5, 4), 1000),
    small = simulateBlocks(small, rep_len(1:3, 9), mixed(9, 5, 5), 1000))
formats <- list(two = c("best", "pairs"), three = c("best_worst", "places"),
                four = c("ranks", "pairs"), linked = c("ranks", "places"),
                small = "ranks")
others <- c("lmean", "uc", "simple2", "simple3", "simple5")

for (name in names(designs)) for (format in formats[[name]]) {
    sim <- designs[[name]]
    data <- answersAs(sim, format)
    # Rows that must be left out by both.
    # ES: Filas que ambos deben dejar fuera.
    data[1, 1] <- NA
    data[2, 1] <- if (format == "ranks") data[2, 2] else 9
    parsed <- helper(".tl_read_text")(sim$text)
    design <- helper(".tl_design")(parsed$traits, parsed$blocks, size = sim$size)
    input <- helper(".tl_model_input")(
        design, helper(".tl_answers")(design, data, names(data), format, FALSE))
    ours <- helper(".tl_fit_model")(input)
    # The other models once per design: they do not depend on the format.
    # ES: Los demás modelos una vez por diseño: no dependen del formato.
    models <- if (format == formats[[name]][1])
        stats::setNames(lapply(others, function(m) helper(".tl_fit_other")(input, m, irt = ours)), others)
    models <- Filter(function(m) is.null(m$problem), models)
    env <- new.env()
    env$data <- data
    corrected <- eval(parse(text = paste(
        helper(".tl_design_code")(design),
        helper(".tl_estimation_code")("ULSMV", FALSE, format, names(data)), sep = "\n")), env)
    n <- length(sim$name)
    e <- parameterEstimates(env$fit)
    raw <- e$est[match(paste0("L", 1:n), e$label)]
    raw <- ifelse(is.na(raw), -e$est[match(paste0("L_", 1:n), e$label)], raw)
    r <- e$est[e$op == "~~" & grepl("^Trait", e$lhs) & e$lhs != e$rhs]
    m <- fitMeasures(env$fit)
    if (sim$size == 2)
        corrected <- m[c("df.scaled", "rmsea.scaled", "cfi.scaled")]
    stopifnot(
        length(input$used) == nrow(data) - 2, nrow(env$y) == nrow(data) - 2,
        length(ours$problems) == 0,
        all.equal(raw, ours$loadings$loading, tolerance = 2e-3),
        all.equal(r, ours$correlations$r, tolerance = 2e-3),
        all.equal(unname(as.numeric(corrected)),
                  unlist(ours$fit[c("df", "rmsea", "cfi")], use.names = FALSE), tolerance = 2e-3))
    cat(sprintf("%-7s %-10s equal to the code of the report. df = %d, CFI = %.3f, r of the loadings with the simulated ones = %.3f\n",
                name, format, as.integer(ours$fit$df), ours$fit$cfi,
                stats::cor(ours$loadings$std, sim$loading[match(ours$loadings$statement, sim$name)])))
    if (length(models) == 0)
        next
    code <- helper(".tl_estimation_code")("ULSMV", FALSE, format, names(data), models)
    suppressWarnings(eval(parse(text = sub(".*# Other models", "", code)), env))
    for (model in names(models)) {
        theirs <- fitMeasures(env[[paste0("fit_", model)]], "chisq.scaled")
        stopifnot(all.equal(as.numeric(theirs), models[[model]]$fit$chisq, tolerance = 2e-3))
        cat(sprintf("        %-10s equal to ThurMod and lavaan: chi-square %.2f\n", model, theirs))
    }
}

# Probability of every order, each one as a region of the normal distribution of
# the three differences between consecutive statements.
# ES: Probabilidad de cada orden, como región de la distribución normal de las
# tres diferencias entre afirmaciones consecutivas.
if (requireNamespace("mvtnorm", quietly = TRUE)) {
    pars <- list(loading = c(0.9, -0.7, 0.6, 0.8), unique = c(1, 0.6, 1.3, 0.8),
                 trait = c(1, 2, 2, 1))
    mean <- c(0.3, -0.2, 0.1, 0)
    combos <- utils::combn(4, 2)
    pars$threshold <- -(mean[combos[1, ]] - mean[combos[2, ]])
    orders <- helper(".tl_orders")(4)
    theta <- c(0.7, -0.4)
    ours <- exp(helper(".tl_posterior")(
        matrix(theta, 24, 2, byrow = TRUE),
        helper(".tl_order_terms")(orders$y, t(1:4), pars), matrix(0, 2, 2))$value)
    theirs <- apply(orders$orders, 1, function(o) {
        a <- matrix(0, 3, 4)
        a[cbind(1:3, o[1:3])] <- 1
        a[cbind(1:3, o[2:4])] <- -1
        mvtnorm::pmvnorm(lower = rep(0, 3), mean = drop(a %*% (mean + pars$loading * theta[pars$trait])),
                         sigma = a %*% (pars$unique * t(a)), algorithm = mvtnorm::TVPACK())
    })
    partial <- orders$y
    partial[, c(4, 5, 6)] <- NA
    first <- orders$orders[, 1] == 1
    alone <- exp(helper(".tl_posterior")(
        matrix(theta, 1, 2), helper(".tl_order_terms")(partial[which(first)[1], , drop = FALSE],
                                                       t(1:4), pars), matrix(0, 2, 2))$value)
    cat(sprintf("Orders of a block of four: largest difference %.1e, sum %.6f\n",
                max(abs(ours - theirs)), sum(ours)))
    stopifnot(max(abs(ours - theirs)) < 1e-8, abs(alone - sum(theirs[first])) < 1e-8)
}
