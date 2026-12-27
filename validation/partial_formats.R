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
# Bias and coverage where the module uses its own statistical methods: unknown
# comparisons (multiple imputation) and repeated statements (corrected errors).
# ES: Sesgo y cobertura donde el módulo usa métodos estadísticos propios:
# comparaciones desconocidas (imputación múltiple) y afirmaciones repetidas
# (errores corregidos).
#
#   1. Most/least with blocks of four and single choice with blocks of three and
#      four, in repeated simulated samples: the loadings must have no bias, their
#      95% intervals must hold the true loading and those of the scores the true
#      trait, close to 95 times in 100. It also reports how many independent
#      completions the chain is worth and how often it reaches its limits, and what
#      the intervals were when the completions were taken as independent.
#   2. Linked blocks with known parameters: the scores need the correction of
#      .tl_linked_factor() to reach 95%.
# ES: 1: más/menos con bloques de cuatro y elección única con bloques de tres y
#   cuatro, en muestras simuladas repetidas: las cargas no deben tener sesgo, sus
#   intervalos del 95 % deben contener la carga verdadera y los de las puntuaciones
#   el rasgo verdadero, cerca de 95 veces de cada 100. También da a cuántas
#   compleciones independientes equivale la cadena, cada cuánto llega a sus límites y cómo
#   eran los intervalos cuando las compleciones se tomaban como independientes. 2: bloques enlazados con
#   parámetros conocidos: las puntuaciones necesitan la corrección de
#   .tl_linked_factor() para llegar al 95 %.
#
# Run / Ejecutar: Rscript validation/partial_formats.R [samples / muestras]
# Each sample takes about three minutes; the workflow runs one, and the samples run in
# parallel where the system allows it.
# ES: Cada muestra tarda unos tres minutos; el flujo de trabajo ejecuta una, y las
# muestras van en paralelo si el sistema lo permite.
# -----------------------------------------------------------------------------

suppressPackageStartupMessages(library(ThurstoneLab))
helper <- function(name) getFromNamespace(name, "ThurstoneLab")
source("tests/testthat/helper-designs.R")
samples <- suppressWarnings(as.integer(commandArgs(TRUE)[1]))
if (is.na(samples)) samples <- 1
cores <- if (.Platform$OS.type == "unix") max(1, parallel::detectCores()) else 1

inputOf <- function(sim, format) {
    data <- answersAs(sim, format)
    parsed <- helper(".tl_read_text")(sim$text)
    design <- helper(".tl_design")(parsed$traits, parsed$blocks, size = sim$size)
    helper(".tl_model_input")(design, helper(".tl_answers")(design, data, names(data), format, FALSE))
}

# --- 1. Unknown comparisons ---------------------------------------------------
# The same chain is pooled a second time as version 1.1.0 did: its first 300
# completions, as if they were independent. The chain of the first estimation is kept
# for that, so nothing is drawn again.
# ES: La misma cadena se combina otra vez como hacía la versión 1.1.0: sus primeras 300
# compleciones, como si fueran independientes. Para eso se guarda la cadena de la
# primera estimación, así que no se sortea nada de nuevo.
swap <- function(name, value) utils::assignInNamespace(name, value, "ThurstoneLab")
draw_chain <- helper(".tl_partial_chain")
measure_distance <- helper(".tl_chain_distance")
last_chain <- NULL
as_before <- function(input) {
    chain <- last_chain
    chain$fits <- utils::head(chain$fits, 5)
    chain$draws <- utils::head(chain$draws, 300)
    chain$limited <- utils::head(chain$limited, 300)
    swap(".tl_partial_chain", function(...) chain)
    swap(".tl_chain_distance", function(x) 1)
    on.exit({
        swap(".tl_partial_chain", draw_chain)
        swap(".tl_chain_distance", measure_distance)
    })
    helper(".tl_fit_model")(input)
}
cases <- list(list(size = 4, blocks = 6, format = "best_worst"),
              list(size = 3, blocks = 10, format = "best"),
              list(size = 4, blocks = 6, format = "best"))
for (case in cases) {
    n <- case$size * case$blocks
    found <- parallel::mclapply(seq_len(samples), function(seed) {
        set.seed(seed)
        loading <- stats::runif(n, 0.5, 0.85)
        loading[seq(1, n, 3)] <- -loading[seq(1, n, 3)]
        sim <- simulateBlocks(matrix(seq_len(n), ncol = case$size, byrow = TRUE),
                              rep_len(c(1, 2, 3, 2, 3, 1, 3, 1, 2), n), loading, 1000, seed = seed)
        input <- inputOf(sim, case$format)
        swap(".tl_partial_chain", function(...) last_chain <<- draw_chain(...))
        model <- helper(".tl_fit_model")(input)
        # A sample without a usable solution gives no intervals: it is only counted.
        # ES: Una muestra sin solución utilizable no da intervalos: solo se cuenta.
        if (length(model$problems) > 0)
            return(paste(vapply(model$problems, `[[`, character(1), "code"), collapse = ", "))
        s <- helper(".tl_scores")(input$y[input$used, ], input$blocks, model$pars, model$correlation)
        l <- model$loadings
        truth <- loading[match(l$statement, sim$name)]
        before <- as_before(input)
        b <- before$loadings
        data.frame(bias = mean(sign(truth) * (l$std - truth)), rmse = sqrt(mean((l$std - truth)^2)),
                   inside = mean(l$lower < truth & truth < l$upper),
                   scores = mean(abs(s$score - sim$theta) < 1.96 * s$se),
                   r_bias = mean(model$correlations$r) - 0.3,
                   r_inside = mean(model$correlations$lower < 0.3 & 0.3 < model$correlations$upper),
                   steps = model$imputations, fewest = model$independent[1],
                   most = model$independent[2], limited = model$limited,
                   half = mean(l$upper - l$lower) / 2,
                   before_inside = mean(b$lower < truth & truth < b$upper),
                   before_r_inside = mean(before$correlations$lower < 0.3 &
                                              0.3 < before$correlations$upper),
                   before_half = mean(b$upper - b$lower) / 2)
    }, mc.cores = cores, mc.preschedule = FALSE)
    stopifnot(!vapply(found, inherits, logical(1), "try-error"))
    usable <- vapply(found, is.data.frame, logical(1))
    if (!all(usable))
        cat(sprintf("%-10s blocks of %d: %d of %d samples without a usable solution (%s)\n",
                    case$format, case$size, sum(!usable), samples,
                    paste(unique(unlist(found[!usable])), collapse = "; ")))
    stopifnot(mean(usable) >= 0.8)
    found <- found[usable]
    m <- colMeans(do.call(rbind, found))
    cat(sprintf("%-10s blocks of %d, %d samples: bias %.3f, typical error %.3f, coverage of the loadings %.1f%%, of the scores %.1f%%\n",
                case$format, case$size, length(found), m[1], m[2], 100 * m[3], 100 * m[4]))
    cat(sprintf("           correlations between traits (true .30): bias %.3f, coverage %.1f%%\n",
                m[5], 100 * m[6]))
    cat(sprintf("           %.0f completions worth from %.0f to %.0f independent ones; %.0f%% reached a limit\n",
                m[7], m[8], m[9], 100 * m[10]))
    cat(sprintf(paste("           pooled as in 1.1.0 and now: coverage of the loadings %.1f%% and %.1f%%,",
                      "of the correlations %.1f%% and %.1f%%; half width of the loadings %.3f and %.3f\n"),
                100 * m[["before_inside"]], 100 * m[["inside"]], 100 * m[["before_r_inside"]],
                100 * m[["r_inside"]], m[["before_half"]], m[["half"]]))
    stopifnot(abs(m[["bias"]]) < 0.05, m[["inside"]] > if (samples < 10) 0.75 else 0.90,
              m[["scores"]] > 0.91, m[["scores"]] < 0.975)
}

# --- 2. Repeated statements -----------------------------------------------------
# A chain of blocks in which every statement appears twice or three times.
# ES: Una cadena de bloques en la que cada afirmación aparece dos o tres veces.
set.seed(5)
n <- 24
loading <- stats::runif(n, 0.5, 0.85) * ifelse(seq_len(n) %% 5 == 0, -1, 1)
base <- matrix(seq_len(n), ncol = 3, byrow = TRUE)
turn <- function(by) cbind(base[, 1], base[c((1 + by):8, seq_len(by)), 2],
                           base[c((1 + 2 * by):8, seq_len(2 * by)), 3])
for (blocks in list(rbind(base, turn(1)), rbind(base, turn(1), turn(2)))) {
    sim <- simulateBlocks(blocks, rep_len(1:3, n), loading, 4000, seed = 9)
    input <- inputOf(sim, "ranks")
    at <- match(input$statements, sim$name)
    unique <- 1 - loading[at]^2
    pars <- list(loading = loading[at], unique = unique, trait = input$trait,
                 threshold = -(sim$mean[at][input$pairs$first] - sim$mean[at][input$pairs$second]))
    correlation <- matrix(0.3, 3, 3)
    diag(correlation) <- 1
    s <- helper(".tl_scores")(input$y, input$blocks, pars, correlation)
    factor <- helper(".tl_linked_factor")(input, pars, correlation)
    inside <- function(se) mean(abs(s$score - sim$theta) < 1.96 * se)
    before <- inside(s$se)
    after <- inside(sweep(s$se, 2, factor, `*`))
    cat(sprintf("%d linked blocks: coverage of the scores %.1f%% without the correction, %.1f%% with it (factors %s)\n",
                nrow(blocks), 100 * before, 100 * after, paste(sprintf("%.2f", factor), collapse = ", ")))
    stopifnot(after > 0.935, after < 0.965)
}
