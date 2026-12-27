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
# Comparison between groups that do not differ, with real answers.
# ES: Comparación entre grupos que no difieren, con respuestas reales.
#
# Each version of the HEXACO-60 (Li et al., 2025; data/README.md) is split at random into
# two halves of about 270 persons. The halves differ only by chance, so no block should be
# flagged. It also counts how many pairs can be compared: with 60 statements and so few
# persons, many groups have no usable solution. Each half is estimated with lavaan, as the
# analysis does, from the solution of all the persons if it can be used.
# ES: Cada versión del HEXACO-60 (Li et al., 2025; data/README.md) se parte al azar en dos
# mitades de unas 270 personas. Las mitades solo difieren por azar, así que no debería
# señalarse ningún bloque. También cuenta cuántas parejas se pueden comparar: con 60
# afirmaciones y tan pocas personas, muchos grupos no tienen una solución utilizable. Cada
# mitad se estima con lavaan, como el análisis, desde la solución de todas las personas si
# se puede usar.
#
# Run / Ejecutar: Rscript validation/real_halves.R [pairs of halves per version, 1]
# -----------------------------------------------------------------------------

suppressPackageStartupMessages(library(ThurstoneLab))
helper <- function(name) getFromNamespace(name, "ThurstoneLab")
halves <- as.integer(c(commandArgs(TRUE), 1)[1])
cores <- if (.Platform$OS.type == "unix") max(1, parallel::detectCores()) else 1

read_version <- function(v) {
    data <- utils::read.csv(sprintf("data/thurstonelab_hexaco_v%d.csv", v))[-1]
    names <- names(data)
    trait <- sub("^b[0-9]+_([HEXACO])[0-9]+(_r)?$", "\\1", names)
    reversed <- grepl("_r$", names)
    design <- helper(".tl_design")(
        lapply(c("H", "E", "X", "A", "C", "O"), function(k) list(
            label = k, vars = as.list(names[trait == k & !reversed]),
            reversed = as.list(names[trait == k & reversed]))),
        lapply(1:20, function(b) stats::setNames(as.list(names[3 * b - 2:0]), c("s1", "s2", "s3"))))
    helper(".tl_model_input")(design, helper(".tl_answers")(design, data, NULL, "ranks", FALSE))
}
inputs <- lapply(1:4, read_version)
usable <- function(model) !is.null(model$loadings) && length(model$problems) == 0
all <- parallel::mclapply(inputs, helper(".tl_fit_model"), mc.cores = cores)
stopifnot(vapply(all, usable, logical(1)) == c(TRUE, FALSE, TRUE, TRUE))

jobs <- expand.grid(half = seq_len(halves), version = 1:4)
found <- parallel::mclapply(seq_len(nrow(jobs)), function(j) {
    v <- jobs$version[j]
    input <- inputs[[v]]
    if (usable(all[[v]])) {
        input$held <- all[[v]]$held
        input$start <- c(all[[v]]$pars[c("loading", "unique")],
                         list(correlation = all[[v]]$correlation))
    }
    set.seed(100 * v + jobs$half[j])
    first <- sample(input$used, length(input$used) %/% 2)
    values <- lapply(list(first, setdiff(input$used, first)), function(rows) {
        own <- input
        own$used <- rows
        own$n_total <- length(rows)
        model <- helper(".tl_fit_model")(own)
        if (usable(model)) helper(".tl_group_values")(model, own)
    })
    if (any(vapply(values, is.null, logical(1))))
        return(NULL)
    helper(".tl_compare_groups")(values[[1]], values[[2]], input)
}, mc.cores = cores, mc.preschedule = FALSE)
stopifnot(!vapply(found, inherits, logical(1), "try-error"))
compared <- !vapply(found, is.null, logical(1))
flagged <- vapply(found[compared], function(f) length(f$flagged), integer(1))
for (v in 1:4)
    cat(sprintf("Version %d: %d of %d pairs of halves could be compared\n", v,
                sum(compared[jobs$version == v]), halves))
cat(sprintf("All: %d of %d compared; blocks flagged in %d of them\n", sum(compared), nrow(jobs),
            sum(flagged > 0)))
# At most 5% of the pairs may have a false alarm; with few pairs, one is possible.
# ES: Como mucho el 5 % de las parejas puede tener una falsa alarma; con pocas, cabe una.
stopifnot(sum(flagged > 0) <= stats::qbinom(0.99, sum(compared), 0.05))
