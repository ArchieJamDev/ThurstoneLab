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
# How far apart two completions of the unknown comparisons must be to be independent.
# ES: A qué distancia dejan de depender dos compleciones de las comparaciones sin conocer.
#
# One simulated sample of 1000 persons per format and a chain of 1000 completions, longer
# than the one of the module. It prints the average autocorrelation of the standardized
# loadings at 1, 10 and 60 steps, and the distance of .tl_chain_distance() for the loadings
# and the correlations between traits. It is why the module goes on up to 600 completions
# and counts the independent ones. partial_formats.R checks the intervals that result.
# ES: Una muestra simulada de 1000 personas por formato y una cadena de 1000 compleciones,
# más larga que la del módulo. Imprime la autocorrelación media de las cargas
# estandarizadas a 1, 10 y 60 pasos, y la distancia de .tl_chain_distance() en las cargas y
# las correlaciones entre rasgos. Es la razón por la que el módulo sigue hasta 600
# compleciones y cuenta las independientes. partial_formats.R comprueba los intervalos que
# resultan.
#
# Run / Ejecutar: Rscript validation/chain_dependence.R [completions / compleciones, 1000]
# -----------------------------------------------------------------------------

suppressPackageStartupMessages(library(ThurstoneLab))
helper <- function(name) getFromNamespace(name, "ThurstoneLab")
source("tests/testthat/helper-designs.R")
steps <- as.integer(c(commandArgs(TRUE), 1000)[1])
cores <- if (.Platform$OS.type == "unix") max(1, parallel::detectCores()) else 1

# The same design and parameters as the first sample of partial_formats.R.
# ES: El mismo diseño y los mismos parámetros que la primera muestra de partial_formats.R.
cases <- list(list(size = 4, blocks = 6, format = "best_worst"),
              list(size = 3, blocks = 10, format = "best"),
              list(size = 4, blocks = 6, format = "best"))
found <- parallel::mclapply(cases, function(case) {
    n <- case$size * case$blocks
    set.seed(1)
    loading <- stats::runif(n, 0.5, 0.85)
    loading[seq(1, n, 3)] <- -loading[seq(1, n, 3)]
    sim <- simulateBlocks(matrix(seq_len(n), ncol = case$size, byrow = TRUE),
                          rep_len(c(1, 2, 3, 2, 3, 1, 3, 1, 2), n), loading, 1000, seed = 1)
    data <- answersAs(sim, case$format)
    parsed <- helper(".tl_read_text")(sim$text)
    design <- helper(".tl_design")(parsed$traits, parsed$blocks, size = sim$size)
    input <- helper(".tl_model_input")(
        design, helper(".tl_answers")(design, data, names(data), case$format, FALSE))
    # No statement is repeated, so each block has its own scale.
    # ES: No se repite ninguna afirmación, así que cada bloque tiene su propia escala.
    of <- helper(".tl_block_groups")(input$blocks)
    groups <- list(pair = of[input$pairs$block], item = of[vapply(seq_along(input$statements),
        function(i) which(rowSums(input$blocks == i) > 0)[1], integer(1))])
    chain <- helper(".tl_with_seed")(2026, helper(".tl_partial_chain")(
        input, input$y[input$used, ], "ULSMV", function() NULL, groups,
        rounds = 1, steps = steps, burn_in = 50))
    std <- vapply(chain$draws, function(d) d$loading / sqrt(d$loading^2 + d$unique), numeric(n))
    r <- rowMeans(apply(std, 1, function(x) stats::acf(x, lag.max = 60, plot = FALSE)$acf[c(2, 11, 61)]))
    distance <- length(chain$draws) / helper(".tl_chain_worth")(chain$draws)
    list(case = case, steps = length(chain$draws), r = r, distance = distance)
}, mc.cores = cores, mc.preschedule = FALSE)
stopifnot(!vapply(found, inherits, logical(1), "try-error"))
for (f in found)
    cat(sprintf(paste("%-10s %2d blocks of %d, %d completions: autocorrelation of the loadings at 1, 10 and",
                      "60 steps %.2f, %.2f, %.2f; distance: median %.0f, largest %.0f\n"),
                f$case$format, f$case$blocks, f$case$size, f$steps, f$r[1], f$r[2], f$r[3],
                stats::median(f$distance), max(f$distance)))
middle <- vapply(found, function(f) stats::median(f$distance), numeric(1))
# Most/least hardly depends on the completion before; a single choice does.
# ES: Más/menos apenas depende de la compleción anterior; la elección única, sí.
stopifnot(middle[1] < 5, middle[2:3] > 5)
