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
# Time and memory of the main analysis by size, the reason for .tl_limits.
# ES: Tiempo y memoria del análisis principal según el tamaño, la razón de .tl_limits.
#
# Simulated answers, one thread, each case in an R of its own, one after the other. The
# figures depend on the computer and on its matrix library, whose name is printed: the
# documents give those of one server and nobody has to get the same ones. That is why
# this script checks nothing and is not in the workflow. The memory is the peak of the
# process and is only read on Linux.
# ES: Respuestas simuladas, un hilo, cada caso en su propio R, uno tras otro. Las cifras
# dependen del equipo y de su biblioteca de matrices, cuyo nombre se imprime: los
# documentos dan las de un servidor y nadie tiene que obtener las mismas. Por eso este
# script no comprueba nada y no está en el flujo de trabajo. La memoria es el máximo del
# proceso y solo se lee en Linux.
#
# Run / Ejecutar: Rscript validation/timings.R [cases / casos: all]
#   all, or some of / todos, o algunos de: ranks30 ranks60 ranks90 ranks120 best30 best60
#   persons20000 dif scores10000 scores40000 scoresfour
#   About 20 minutes with a fast matrix library, and ranks120 needs 8 GB; much more
#   without one.
#   ES: Unos 20 minutos con una biblioteca de matrices rápida, y ranks120 necesita 8 GB;
#   mucho más sin ella.
# -----------------------------------------------------------------------------

cases <- c("ranks30", "ranks60", "ranks90", "ranks120", "best30", "best60", "persons20000",
           "dif", "scores10000", "scores40000", "scoresfour")
chosen <- commandArgs(TRUE)
alone <- identical(chosen[1], "--case")
if (!alone) {
    if (length(chosen) == 0 || identical(chosen, "all"))
        chosen <- cases
    stopifnot(chosen %in% cases)
    cat("Matrix library:", normalizePath(extSoftVersion()[["BLAS"]], mustWork = FALSE), "\n")
    if (file.exists("/proc/cpuinfo"))
        cat("Processor:", sub(".*: ", "", grep("model name", readLines("/proc/cpuinfo"), value = TRUE)[1]), "\n")
    for (case in chosen)
        system2(file.path(R.home("bin"), "Rscript"), c("validation/timings.R", "--case", case),
                env = c("OPENBLAS_NUM_THREADS=1", "OMP_NUM_THREADS=1"))
    quit()
}

suppressPackageStartupMessages(library(ThurstoneLab))
helper <- function(name) getFromNamespace(name, "ThurstoneLab")
source("tests/testthat/helper-designs.R")
case <- chosen[2]

inputOf <- function(sim, format) {
    data <- answersAs(sim, format)
    parsed <- helper(".tl_read_text")(sim$text)
    design <- helper(".tl_design")(parsed$traits, parsed$blocks, size = sim$size)
    helper(".tl_model_input")(design, helper(".tl_answers")(design, data, names(data), format, FALSE))
}
seconds <- function(expr) system.time(expr)[["elapsed"]]
report <- function(what, time, more = "") {
    # Before reading the memory. ES: Antes de leer la memoria.
    force(time)
    peak <- if (file.exists("/proc/self/status"))
        as.numeric(gsub("[^0-9]", "", grep("VmHWM", readLines("/proc/self/status"), value = TRUE))) / 1024^2
    cat(sprintf("%-68s %6.0f s%s%s\n", what, time,
                if (length(peak)) sprintf(", %.1f GB", peak) else "", more))
}
size <- as.integer(sub("[a-z]+", "", case))

if (grepl("^(ranks|best)[0-9]", case)) {
    format <- sub("[0-9]+", "", case)
    input <- inputOf(threeByThree(size / 3, 1000), format)
    time <- seconds(model <- helper(".tl_fit_model")(input))
    report(sprintf("%d comparisons, %s, 1000 persons: model", size,
                   if (format == "ranks") "complete ranks" else "single choice"), time,
           if (length(model$problems) > 0) ", without a usable solution" else "")
} else if (case == "persons20000") {
    input <- inputOf(threeByThree(20, 20000), "ranks")
    report("60 comparisons, complete ranks, 20000 persons: model",
           seconds(helper(".tl_fit_model")(input)))
} else if (case == "dif") {
    # The worst case: ten of the twenty blocks work differently and leave one by one.
    # ES: El peor caso: diez de los veinte bloques funcionan distinto y salen de uno en uno.
    sim <- threeByThree(20, 1000)
    first <- inputOf(sim, "ranks")
    for (b in 1:10)
        sim$utility[[b]][, 1 + b %% 3] <- sim$utility[[b]][, 1 + b %% 3] + (-1)^b
    second <- inputOf(sim, "ranks")
    models <- lapply(list(first, second), helper(".tl_fit_model"))
    values <- lapply(models, helper(".tl_group_values"), first)
    stops <- numeric(0)
    time <- seconds(found <- helper(".tl_find_dif")(
        values[[1]], list(second = values[[2]]), first, function() stops <<- c(stops, proc.time()[["elapsed"]])))
    stopifnot(!inherits(found[[1]], "error"))
    report("60 comparisons, one pair of groups: search for blocks that differ", time,
           sprintf(", %d blocks out, at most %.1f s between checkpoints",
                   length(found[[1]]$flagged), max(diff(stops))))
} else {
    # Scores with the parameters that generated the answers.
    # ES: Puntuaciones con los parámetros que generaron las respuestas.
    four <- case == "scoresfour"
    persons <- if (four) 2000 else size
    sim <- if (four) simulateBlocks(matrix(1:60, ncol = 4, byrow = TRUE), rep_len(c(1, 2, 3, 2, 3, 1), 60),
                                    rep_len(c(-0.6, 0.7, 0.8), 60), persons)
           else threeByThree(20, persons)
    input <- inputOf(sim, "ranks")
    at <- match(input$statements, sim$name)
    pars <- list(loading = sim$loading[at], unique = 1 - sim$loading[at]^2, trait = input$trait,
                 threshold = sim$mean[at][input$pairs$second] - sim$mean[at][input$pairs$first])
    correlation <- matrix(0.3, 3, 3)
    diag(correlation) <- 1
    report(sprintf("%d comparisons in blocks of %d, %d persons: scores", nrow(input$pairs), sim$size, persons),
           seconds(helper(".tl_scores")(input$y, input$blocks, pars, correlation)))
}
