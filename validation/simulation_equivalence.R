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
# The simulation of designs against lavaan and against its own promises.
# ES: La simulación de diseños frente a lavaan y frente a sus propias promesas.
#
# Part 1 estimates the same simulated samples with the fast estimation that the plan
# uses and with .tl_fit_model(), which uses lavaan: the tables must be equal, and so
# must be the samples declared not usable. Part 2 runs the R code that the plan shows.
# Part 3 takes the number of blocks that the plan advises and checks, with other
# persons, that they reach the target.
# ES: La parte 1 estima las mismas muestras simuladas con la estimación rápida que usa
# el plan y con .tl_fit_model(), que usa lavaan: las tablas deben ser iguales, y
# también las muestras declaradas no utilizables. La parte 2 ejecuta el código R que
# muestra el plan. La parte 3 toma el número de bloques que aconseja el plan y
# comprueba, con otras personas, que alcanzan el objetivo.
#
# Run / Ejecutar: Rscript validation/simulation_equivalence.R [samples per case, 5]
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({
    library(ThurstoneLab)
    library(ThurMod)
    library(lavaan)
})
helper <- function(name) getFromNamespace(name, "ThurstoneLab")
samples <- as.integer(c(commandArgs(TRUE), 5)[1])
assumed <- list(loadings = c(0.45, 0.85), r = 0.2, attraction = 1, seed = 11)
plan_of <- function(...) {
    d <- helper(".tl_regular_design")(...)
    helper(".tl_plan_text")(d$text, ncol(d$blocks), assumed)
}

# --- 1. The fast estimation against lavaan -------------------------------------
cases <- list(
    list(name = "3 traits, 8 blocks of 3", design = list(3, 8, 3), n = c(100, 300, 1000)),
    list(name = "5 traits, 15 blocks of 2", design = list(5, 15, 2), n = c(100, 300, 1000)),
    list(name = "4 traits, 5 blocks of 4", design = list(4, 5, 4), n = c(100, 300, 1000)),
    list(name = "3 traits, 6 blocks of 3, 3 more linked", design = list(3, 6, 3, 1 / 3, 3),
         n = c(100, 300, 1000)))
check <- function(case, n) {
    plan <- do.call(plan_of, case$design)$plan
    input <- plan$input
    input$used <- seq_len(n)
    input$n_total <- n
    input$partial <- FALSE
    input$format <- "ranks"
    worst <- c(std = 0, r = 0, se = 0, empty = 0)
    usable <- c(quick = 0, slow = 0)
    seconds <- c(quick = 0, slow = 0)
    same <- 0
    for (k in seq_len(samples)) {
        set.seed(1000 * n + k)
        input$y <- helper(".tl_simulate")(n, input, plan$pars, plan$correlation)$y
        colnames(input$y) <- paste0("i", input$pairs$first, "i", input$pairs$second)
        if (any(colMeans(input$y) %in% 0:1)) {
            same <- same + 1
            next
        }
        seconds[1] <- seconds[1] + system.time(quick <- helper(".tl_quick_fit")(input))[3]
        seconds[2] <- seconds[2] + system.time(slow <- suppressWarnings(
            helper(".tl_fit_model")(input)))[3]
        ok <- c(length(quick$problems) == 0, length(slow$problems) == 0)
        usable <- usable + ok
        same <- same + (ok[1] == ok[2])
        # lavaan may list the pairs of traits in another order.
        # ES: lavaan puede listar los pares de rasgos en otro orden.
        pair <- function(m) apply(m$correlations[c("first", "second")], 1, function(x)
            paste(sort(x), collapse = " "))
        # With an answer that nobody gave to two comparisons at once, lavaan replaces
        # the zero by a half and its errors change; that is shown apart, not checked.
        # ES: Si nadie dio una de las respuestas conjuntas a dos comparaciones, lavaan
        # cambia el cero por un medio y sus errores varían; se muestra aparte, sin
        # comprobarlo.
        y <- input$y
        empty <- min(crossprod(y), crossprod(1 - y),
                     (crossprod(y, 1 - y))[!diag(ncol(y))]) == 0
        if (all(ok)) {
            errors <- if (empty) "empty" else "se"
            worst <- pmax(worst, c(
                std = max(abs(quick$loadings$std - slow$loadings$std)),
                r = max(abs(quick$correlations$r -
                                slow$correlations$r[match(pair(quick), pair(slow))])),
                se = 0, empty = 0))
            worst[errors] <- max(worst[errors],
                                 abs(quick$loadings$std_se / slow$loadings$std_se - 1))
        }
    }
    cat(sprintf(paste("%-40s n = %4d: usable %d and %d of %d; largest difference: loadings %.1e,",
                      "correlations %.1e, errors %.1e (%.1e with empty cells);",
                      "%.1f s and %.1f s\n"), case$name, n,
                usable[1], usable[2], samples, worst[1], worst[2], worst[3], worst[4],
                seconds[1], seconds[2]))
    stopifnot(worst[1:3] < 1e-3)
    same
}
jobs <- unlist(lapply(cases, function(case) lapply(case$n, function(n)
    list(case = case, n = n))), recursive = FALSE)
# In parallel where the system allows it. ES: En paralelo si el sistema lo permite.
found <- parallel::mclapply(jobs, function(job) check(job$case, job$n), mc.preschedule = FALSE,
                            mc.cores = if (.Platform$OS.type == "unix") 4 else 1)
stopifnot(vapply(found, is.numeric, logical(1)))
total <- samples * length(jobs)
agree <- sum(unlist(found))
cat(sprintf("Same decision on the sample: %d of %d\n\n", agree, total))
stopifnot(agree >= 0.95 * total)

# --- 2. The R code that the plan shows ------------------------------------------
for (size in 2:4) {
    one <- plan_of(3, 8, size, 1 / 3, 2)
    made <- helper(".tl_plan_code")(one$plan, one$design, 1500, 5)
    code <- paste(helper(".tl_design_code")(one$design), made$code,
                  helper(".tl_estimation_code")("ULSMV", columns = made$columns), sep = "\n\n")
    run <- new.env(parent = globalenv())
    utils::capture.output(suppressWarnings(eval(parse(text = code), run)))
    found <- standardizedSolution(run$fit)
    r <- found$est.std[found$op == "~~" & found$lhs != found$rhs & grepl("^Trait", found$lhs)]
    raw <- parameterEstimates(run$fit)
    # The raw loadings have a scale of their own with blocks of three and four, so
    # they are compared by their correlation with the assumed ones.
    # ES: Las cargas brutas tienen una escala propia con bloques de tres y cuatro, así
    # que se comparan por su correlación con las supuestas.
    label <- paste0("L", seq_along(one$plan$std))
    loading <- raw$est[match(label, raw$label)]
    known <- !is.na(loading)
    fit <- stats::cor(loading[known], one$plan$pars$loading[known])
    cat(sprintf("Code of the plan, blocks of %d: loadings against the assumed ones, r = %.3f\n",
                size, fit))
    stopifnot(lavInspect(run$fit, "converged"), fit > 0.95)
}

# --- 3. The number of blocks advised -------------------------------------------
cat("\n")
for (reverse in c(1 / 3, 0)) {
    reached <- mean(helper(".tl_plan_design")(plan_of(3, 8, 3, reverse)$plan, 11))
    needed <- helper(".tl_blocks_needed")(3, 8, 3, reverse, reached, 0.75, assumed)
    check <- mean(helper(".tl_plan_design")(plan_of(3, needed$blocks, 3, reverse)$plan, 99, 4000))
    cat(sprintf(paste("Blocks of 3 for .75, %.0f%% reverse-keyed: %d; with 4000 other persons",
                      "they give %.3f\n"), 100 * reverse, needed$blocks, check))
    stopifnot(abs(check - 0.75) < 0.03)
}
cat("\nEverything agrees\n")
