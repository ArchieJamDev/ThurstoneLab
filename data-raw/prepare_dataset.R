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
# Build the bundled example dataset (simulated).
# ES: Construir el conjunto de datos de ejemplo incluido (simulado).
#
# 1000 simulated persons rank 30 statements of three uncorrelated traits (A, B,
# C) in ten blocks of three. Each block has one statement of each trait and one
# of the three is reverse-keyed (its name ends in _r). The utility of a
# statement is mean + loading * trait + unique error (Thurstone's law of
# comparative judgment); 1 = most preferred of the block, 3 = least preferred.
# ES: 1000 personas simuladas ordenan 30 afirmaciones de tres rasgos sin
# correlación (A, B, C) en diez bloques de tres. Cada bloque tiene una
# afirmación de cada rasgo y una de las tres es inversa (su nombre termina en
# _r). La utilidad de una afirmación es media + carga * rasgo + error único (ley
# del juicio comparativo de Thurstone); 1 = la preferida del bloque, 3 = la
# menos preferida.
#
# These data show how the module works. They are not evidence of its validity.
# ES: Estos datos muestran cómo funciona el módulo. No son prueba de validez.
#
# Run from the repository root / Ejecutar desde la raíz del repositorio:
#   Rscript data-raw/prepare_dataset.R
# -----------------------------------------------------------------------------

set.seed(2026)

n_persons <- 1000
n_blocks <- 10
n_statements <- 3 * n_blocks
trait <- rep(1:3, n_blocks)
reverse <- as.vector(vapply(seq_len(n_blocks), function(b) 1:3 == (b - 1) %% 3 + 1, logical(3)))

loading <- stats::runif(n_statements, 0.45, 0.85) * ifelse(reverse, -1, 1)
average <- stats::runif(n_statements, -1, 1)
traits <- matrix(stats::rnorm(3 * n_persons), ncol = 3)
error <- matrix(stats::rnorm(n_statements * n_persons), ncol = n_statements) %*%
    diag(sqrt(1 - loading^2))
utility <- sweep(traits[, trait], 2, loading, `*`) + error
utility <- sweep(utility, 2, average, `+`)

ranks <- do.call(cbind, lapply(seq_len(n_blocks), function(b)
    t(apply(-utility[, 3 * (b - 1) + 1:3], 1, rank))))
colnames(ranks) <- paste0(sprintf("s%02d_", seq_len(n_statements)), c("A", "B", "C")[trait],
                          ifelse(reverse, "_r", ""))

utils::write.csv(cbind(id = seq_len(n_persons), ranks), "data/thurstonelab_blocks3.csv",
                 row.names = FALSE, quote = FALSE)
