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
# .tl_mplus_syntax()
#
# The model as an Mplus input file, for those who have that program: ThurMod writes it, and
# the starting values take the sign of the declared directions, as in
# .tl_model_syntax(). It is only text: the module never runs Mplus.
# ES: El modelo como archivo de entrada de Mplus, para quien tenga ese programa: lo
# escribe ThurMod, y los valores iniciales toman el signo de las direcciones
# declaradas, como en .tl_model_syntax(). Es solo texto: el módulo nunca ejecuta
# Mplus.
#
# Input: blocks - matrix of statement numbers, sorted within each block; trait,
#   direction - one value per statement.
# -----------------------------------------------------------------------------
.tl_mplus_syntax <- function(blocks, trait, direction, estimator = "ULSMV") {
    file <- tempfile(fileext = ".inp")
    on.exit(unlink(file))
    utils::capture.output(suppressMessages(ThurMod::syntax.mplus(
        blocks, trait, "irt", input_path = file, data_path = "answers.dat",
        fscore_path = "scores.dat", title = "Thurstonian IRT model", estimator = estimator)))
    lines <- readLines(file)
    # A loading is written as *1 (L3), or as *-1 (L_3) when the statement is the
    # second of the comparison, and the difference of two of one trait as *0 (L1_L2).
    # ES: Una carga se escribe como *1 (L3), o como *-1 (L_3) si la afirmación es la
    # segunda de la comparación, y la diferencia de dos de un rasgo como *0 (L1_L2).
    pattern <- "^(i[0-9]+i[0-9]+[*])(-?[0-9]+) [(]L(_?)([0-9]+)(_L?([0-9]+))?[)](.*)$"
    at <- grep(pattern, lines)
    part <- function(k) sub(pattern, paste0("\\", k), lines[at])
    first <- as.integer(part(4))
    second <- suppressWarnings(as.integer(part(6)))
    start <- ifelse(is.na(second), ifelse(nzchar(part(3)), -1, 1) * direction[first],
                    direction[first] - direction[second])
    lines[at] <- paste0(part(1), start, sub("^[^ ]+", "", lines[at]))
    text <- paste(trimws(lines, "right"), collapse = "\n")
    trimws(gsub("\n{3,}", "\n\n", text))
}
