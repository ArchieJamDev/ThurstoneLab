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
# Answers of the persons, in any of the formats that the module reads.
# ES: Respuestas de las personas, en cualquiera de los formatos que lee el
# módulo.
#
# Every format ends in the same table: one column per comparison of a block, 1
# when the first statement was preferred, 0 when the second was, and NA when the
# answer does not say it. Nothing is corrected: an answer that is impossible in
# its format is counted and left out.
# ES: Todos los formatos acaban en la misma tabla: una columna por comparación de
# un bloque, 1 si se prefirió la primera afirmación, 0 si la segunda y NA si la
# respuesta no lo dice. Nada se corrige: una respuesta imposible en su formato
# se cuenta y se deja fuera.
#
# Formats, with the columns that each block of k statements takes:
#   ranks  k: the rank of each statement
#   places k: the statement (its number within the block) in each place
#   pairs  k(k-1)/2: 1 = the first statement was preferred, 0 or 2 = the second
#   best_worst 2: number of the most and of the least preferred statement
#   best   1: number of the most preferred statement
# -----------------------------------------------------------------------------

.tl_format_width <- function(format, size)
    switch(format, ranks = size, places = size, pairs = size * (size - 1) / 2,
           best_worst = 2, best = 1)

# Comparisons that a format never tells, per block.
# ES: Comparaciones que un formato nunca dice, por bloque.
.tl_untold <- function(format, size)
    switch(format, best_worst = (size - 2) * (size - 3) / 2,
           best = (size - 1) * (size - 2) / 2, 0)

# Whole numbers that a format can have, from the first to the last. The reading
# and the R code of the report (.tl_code_answers()) take them from here.
# ES: Números enteros que puede tener un formato, del primero al último. La
# lectura y el código R del informe los toman de aquí.
.tl_format_range <- function(format, size)
    if (format == "pairs") c(0, 2) else c(1, size)

# -----------------------------------------------------------------------------
# .tl_read_numbers()
#
# Columns of the data as a numeric matrix, persons x columns. NA is a missing
# answer; a text that is not a number is Inf, which no format has, so it is
# counted as impossible and never as missing.
# ES: Columnas de los datos en una matriz numérica, personas x columnas. NA es
# una respuesta ausente; un texto que no es un número es Inf, que ningún formato
# tiene, así que se cuenta como imposible y nunca como ausente.
# -----------------------------------------------------------------------------
.tl_read_numbers <- function(data, columns) {
    # A factor without jamovi's values (a text column) is read by its labels:
    # its internal codes only follow the alphabetical order.
    # ES: Un factor sin los valores de jamovi (una columna de texto) se lee por
    # sus etiquetas: sus códigos internos solo siguen el orden alfabético.
    read <- function(column) {
        column <- jmvcore::toNumeric(column)
        if (is.numeric(column))
            return(as.numeric(column))
        text <- trimws(as.character(column))
        number <- suppressWarnings(as.numeric(text))
        number[is.na(number) & !is.na(text) & !text %in% c("", "NA")] <- Inf
        number
    }
    x <- vapply(columns, function(v) read(data[[v]]), numeric(nrow(data)))
    matrix(x, ncol = length(columns))
}

# -----------------------------------------------------------------------------
# .tl_read_block()
#
# Answers to one block. Input: x - its columns (.tl_read_numbers()).
# Output: list(y = persons x comparisons, status = one code per person:
#   "ordered"    the whole order is known
#   "partial"    a valid answer that leaves some comparison unknown
#   "incomplete" some value is missing
#   "tied"       two statements share a rank or a place
#   "invalid"    a value that the format does not have
#   "circular"   A over B, B over C and C over A),
#   impossible = number of values of each column that the format does not have).
# Only "ordered" and "partial" rows have comparisons in y. An impossible value
# comes before the rest: it says that the column or the format is wrong.
# ES: Respuestas a un bloque. Solo las filas "ordered" (orden completo) y
#   "partial" (respuesta válida que deja comparaciones sin conocer) tienen
#   comparaciones en y; las demás están incompletas, empatadas, con un valor que
#   el formato no tiene o son circulares (A sobre B, B sobre C y C sobre A). Un
#   valor imposible va antes que lo demás: dice que la columna o el formato están
#   mal. `impossible` los cuenta en cada columna.
# -----------------------------------------------------------------------------
.tl_read_block <- function(x, format, size, highest_preferred = FALSE) {

    n <- nrow(x)
    pairs <- utils::combn(size, 2)
    status <- rep("ordered", n)
    incomplete <- rowSums(is.na(x)) > 0
    repeated <- function(m) apply(m, 1, anyDuplicated) > 0
    mark <- function(rows, code) status[rows & status == "ordered"] <<- code
    range <- .tl_format_range(format, size)
    impossible <- !is.na(x) & !(x == round(x) & x >= range[1] & x <= range[2])
    mark(rowSums(impossible) > 0, "invalid")
    mark(incomplete, "incomplete")
    y <- matrix(NA_real_, n, ncol(pairs))

    if (format == "ranks") {
        mark(repeated(x), "tied")
        y <- (x[, pairs[1, ], drop = FALSE] < x[, pairs[2, ], drop = FALSE]) * 1
        if (highest_preferred)
            y <- 1 - y
    } else if (format == "places") {
        mark(repeated(x), "tied")
        good <- which(status == "ordered")
        place <- matrix(NA_real_, n, size)
        for (k in seq_len(size))
            place[cbind(good, x[good, k])] <- k
        y <- (place[, pairs[1, ], drop = FALSE] < place[, pairs[2, ], drop = FALSE]) * 1
    } else if (format == "pairs") {
        # 0/1 and 1/2 codings agree in what 1 means, unless one block mixes both.
        # ES: Las codificaciones 0/1 y 1/2 coinciden en lo que significa 1.
        y <- (x == 1) * 1
        wins <- vapply(seq_len(size), function(k)
            rowSums(y[, pairs[1, ] == k, drop = FALSE]) +
                rowSums(1 - y[, pairs[2, ] == k, drop = FALSE]), numeric(n))
        # The numbers of wins are all different only in a strict order.
        # ES: Los números de victorias son todos distintos solo en un orden
        # estricto.
        mark(repeated(matrix(wins, n)), "circular")
    } else {
        if (format == "best_worst")
            mark(repeated(x), "tied")
        for (k in seq_len(ncol(pairs))) {
            a <- pairs[1, k]
            b <- pairs[2, k]
            y[which(x[, 1] == a), k] <- 1
            y[which(x[, 1] == b), k] <- 0
            if (format == "best_worst") {
                y[which(x[, 2] == b), k] <- 1
                y[which(x[, 2] == a), k] <- 0
            }
        }
        if (.tl_untold(format, size) > 0)
            mark(rep(TRUE, n), "partial")
    }
    y[!status %in% c("ordered", "partial"), ] <- NA
    list(y = y, status = status, impossible = colSums(impossible))
}

# -----------------------------------------------------------------------------
# .tl_orders()
#
# Every order of k statements (one per row, from the most to the least
# preferred), and the comparisons that each one implies, in the order of combn().
# ES: Todos los órdenes de k afirmaciones (uno por fila, de la más a la menos
# preferida) y las comparaciones que implica cada uno, en el orden de combn().
# -----------------------------------------------------------------------------
.tl_orders <- function(size) {
    orders <- as.matrix(expand.grid(rep(list(seq_len(size)), size)))[, size:1, drop = FALSE]
    orders <- unname(orders[apply(orders, 1, anyDuplicated) == 0, , drop = FALSE])
    pairs <- utils::combn(size, 2)
    place <- t(apply(orders, 1, order))
    list(orders = orders,
         y = (place[, pairs[1, ], drop = FALSE] < place[, pairs[2, ], drop = FALSE]) * 1)
}

# -----------------------------------------------------------------------------
# .tl_answers()
#
# Answers to every usable block. Input: columns - NULL when each statement is a
# column of the data; otherwise the columns, block after block, in the order in
# which the blocks are declared.
# ES: Respuestas a todos los bloques utilizables. Entrada: columns - NULL cuando
#   cada afirmación es una columna de los datos; si no, las columnas, bloque
#   tras bloque, en el orden en que se declaran los bloques.
#
# Output: list(y = one matrix per block, status = persons x blocks, format,
#   impossible = impossible values of each column, named), or list(expected,
#   found) when the number of columns does not fit the design.
# -----------------------------------------------------------------------------
.tl_answers <- function(design, data, columns = NULL, format = "ranks",
                        highest_preferred = FALSE) {
    width <- .tl_format_width(format, design$size)
    if (!is.null(columns) && length(columns) != width * nrow(design$blocks))
        return(list(expected = width * nrow(design$blocks), found = length(columns)))
    own <- lapply(design$usable, function(i)
        if (is.null(columns)) design$blocks[i, ] else columns[width * (i - 1) + seq_len(width)])
    read <- lapply(own, function(k)
        .tl_read_block(.tl_read_numbers(data, k), format, design$size, highest_preferred))
    impossible <- stats::setNames(unlist(lapply(read, `[[`, "impossible")), unlist(own))
    list(y = lapply(read, `[[`, "y"),
         status = matrix(unlist(lapply(read, `[[`, "status")), nrow = nrow(data)),
         format = format,
         # A statement in two blocks of the boxes is one column, counted once.
         # ES: Una afirmación en dos bloques de las cajas es una columna, contada una vez.
         impossible = impossible[!duplicated(names(impossible))])
}
