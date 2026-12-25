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
# Block design computations.
# ES: Cálculos del diseño de bloques.
#
# Every function here is plain R on plain data (no jamovi objects), so the
# tests and validation/design_equivalence.R can compare it with ThurMod. This
# file does not use ThurMod: previewing a design needs only counting
# and connectivity.
# ES: Todas las funciones son R simple sobre datos simples (sin objetos de
# jamovi), para que las pruebas y validation/design_equivalence.R las comparen
# con ThurMod. Este archivo no usa ThurMod: la vista previa de un diseño
# solo necesita contar y ver qué bloques están conectados.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .tl_read_statements()
#
# Input: traits - the `traits` option (list of label + vars + reversed, the
#   positive and the reverse-keyed statements); default_label - sprintf() pattern, already
#   translated, for a trait without a name.
# Output: list(table = data.frame(statement, trait, direction), traits = trait
#   names in panel order, repeated = statements placed in more than one list).
#   A repeated statement keeps its first place and is always reported.
# ES: Salida: tabla de afirmaciones, rasgos en el orden del panel y afirmaciones
#   puestas en más de una lista. Una afirmación repetida conserva su primer
#   lugar y siempre se informa.
# -----------------------------------------------------------------------------
.tl_read_statements <- function(traits, default_label = "Trait %d") {

    labels <- vapply(seq_along(traits), function(i) {
        label <- traits[[i]]$label
        if (is.null(label) || !nzchar(trimws(label))) sprintf(default_label, i) else trimws(label)
    }, character(1))
    # Two boxes with the same name are two traits.
    # ES: Dos cajas con el mismo nombre son dos rasgos.
    labels <- make.unique(labels, sep = " ")

    positive <- lapply(traits, function(trait) as.character(unlist(trait$vars)))
    reversed <- lapply(traits, function(trait) as.character(unlist(trait$reversed)))
    vars <- Map(c, positive, reversed)
    direction <- unlist(Map(function(p, r) rep(c(1L, -1L), c(length(p), length(r))),
                            positive, reversed))
    statement <- as.character(unlist(vars))
    trait <- rep(labels, lengths(vars))
    first <- !duplicated(statement)

    list(
        table = data.frame(
            statement = statement[first],
            trait = trait[first],
            direction = as.integer(direction)[first],
            stringsAsFactors = FALSE),
        traits = labels[lengths(vars) > 0],
        repeated = unique(statement[!first]))
}

# -----------------------------------------------------------------------------
# .tl_read_blocks()
#
# Input: blocks - the `blocks` option (list of s1, s2, s3).
# Output: character matrix, one row per block and three columns; NA where no
#   statement was chosen.
# ES: Salida: matriz de texto, una fila por bloque y tres columnas; NA donde no
#   se eligió afirmación.
# -----------------------------------------------------------------------------
.tl_read_blocks <- function(blocks) {
    pick <- function(value)
        if (is.null(value) || length(value) == 0 || is.na(value[1]) || !nzchar(value[1]))
            NA_character_ else as.character(value[1])
    cells <- lapply(blocks, function(b) c(pick(b$s1), pick(b$s2), pick(b$s3)))
    matrix(as.character(unlist(cells)), ncol = 3, byrow = TRUE)
}

# -----------------------------------------------------------------------------
# .tl_block_status()
#
# One code per block: "empty", "short" (a slot without statement), "repeated"
# (the same statement twice), "undeclared" (a statement in no trait), "single"
# (three statements of one trait) or "ok". Only "ok" and "single" blocks can be
# compared and enter the rest of the preview.
# ES: Un código por bloque. Solo los bloques "ok" y "single" se pueden comparar
# y entran en el resto de la vista previa.
# -----------------------------------------------------------------------------
.tl_block_status <- function(blocks, statements) {
    vapply(seq_len(nrow(blocks)), function(i) {
        b <- blocks[i, ]
        if (all(is.na(b))) "empty"
        else if (anyNA(b)) "short"
        else if (anyDuplicated(b) > 0) "repeated"
        else if (!all(b %in% statements$statement)) "undeclared"
        else if (length(unique(statements$trait[match(b, statements$statement)])) == 1) "single"
        else "ok"
    }, character(1))
}

# -----------------------------------------------------------------------------
# .tl_pairs()
#
# The comparisons implied by ranking each block: three per block of three.
# ES: Las comparaciones que implica ordenar cada bloque: tres por bloque de
# tres.
# -----------------------------------------------------------------------------
.tl_pairs <- function(blocks, statements, block_no = seq_len(nrow(blocks))) {
    if (nrow(blocks) == 0)
        return(data.frame(block = integer(0), a = character(0), b = character(0),
                          between = logical(0), opposite = logical(0),
                          stringsAsFactors = FALSE))
    pairs <- do.call(rbind, lapply(seq_len(nrow(blocks)), function(i) {
        index <- utils::combn(3, 2)
        data.frame(block = block_no[i], a = blocks[i, index[1, ]], b = blocks[i, index[2, ]],
                   stringsAsFactors = FALSE)
    }))
    a <- match(pairs$a, statements$statement)
    b <- match(pairs$b, statements$statement)
    pairs$between <- statements$trait[a] != statements$trait[b]
    pairs$opposite <- statements$direction[a] != statements$direction[b]
    pairs
}

# -----------------------------------------------------------------------------
# .tl_block_groups()
#
# Number of the linked group of each block: two blocks are in the same group
# when a chain of shared statements joins them (ThurMod::metablock()).
# ES: Número del grupo enlazado de cada bloque: dos bloques están en el mismo
# grupo cuando una cadena de afirmaciones compartidas los une
# (ThurMod::metablock()).
# -----------------------------------------------------------------------------
.tl_block_groups <- function(blocks) {
    group <- seq_len(nrow(blocks))
    for (statement in unique(as.vector(blocks))) {
        rows <- which(rowSums(blocks == statement) > 0)
        joined <- group %in% group[rows]
        group[joined] <- min(group[joined])
    }
    match(group, unique(group))
}

# -----------------------------------------------------------------------------
# .tl_design()
#
# The whole preview in one list. `links_needed` is the smallest number of extra
# blocks of three that would join every group: each one joins at most three
# groups. It equals ThurMod::count.xblocks() for unlinked blocks; that function
# counts rows and does not discount the links a design already has.
# ES: Toda la vista previa en una lista. `links_needed` es el menor número de
# bloques de tres adicionales que uniría todos los grupos: cada uno une como
# mucho tres grupos. Coincide con ThurMod::count.xblocks() si los bloques no
# están enlazados; esa función cuenta filas y no descuenta los enlaces que el
# diseño ya tiene.
# -----------------------------------------------------------------------------
.tl_design <- function(traits, blocks, default_label = "Trait %d") {

    read <- .tl_read_statements(traits, default_label)
    statements <- read$table
    all_blocks <- .tl_read_blocks(blocks)
    status <- .tl_block_status(all_blocks, statements)
    usable <- which(status %in% c("ok", "single"))
    used <- all_blocks[usable, , drop = FALSE]
    pairs <- .tl_pairs(used, statements, usable)

    statements$times <- vapply(statements$statement, function(s) sum(used == s), integer(1),
                               USE.NAMES = FALSE)
    statements$rivals <- vapply(seq_len(nrow(statements)), function(i) {
        s <- statements$statement[i]
        others <- c(pairs$b[pairs$a == s], pairs$a[pairs$b == s])
        rival <- unique(statements$trait[match(others, statements$statement)])
        paste(read$traits[read$traits %in% rival], collapse = ", ")
    }, character(1))

    groups <- .tl_block_groups(used)
    n_groups <- length(unique(groups))
    shared <- any(statements$times > 1)
    type <- if (length(usable) == 0) "none"
        else if (length(usable) == 1) "one"
        else if (n_groups == 1) "linked"
        else if (shared) "partial"
        else "unlinked"

    never <- character(0)
    if (length(read$traits) > 1) {
        trait_of <- function(x) statements$trait[match(x, statements$statement)]
        met <- paste(trait_of(pairs$a), trait_of(pairs$b), sep = "\r")
        combos <- utils::combn(read$traits, 2)
        absent <- apply(combos, 2, function(p)
            !any(c(paste(p[1], p[2], sep = "\r"), paste(p[2], p[1], sep = "\r")) %in% met))
        never <- apply(combos[, absent, drop = FALSE], 2, paste, collapse = " – ")
    }

    list(statements = statements, traits = read$traits, repeated = read$repeated,
         blocks = all_blocks, status = status,
         usable = usable, pairs = pairs, groups = groups, n_groups = n_groups, type = type,
         links_needed = max(0L, as.integer(ceiling((n_groups - 1) / 2))), never = as.character(never))
}

# -----------------------------------------------------------------------------
# .tl_read_ranks()
#
# Ranks of the given statements as a numeric matrix, persons x statements.
# ES: Rangos de las afirmaciones dadas en una matriz numérica, personas x
# afirmaciones.
# -----------------------------------------------------------------------------
.tl_read_ranks <- function(data, statements) {
    # A factor without jamovi's values (a text column) is read by its labels:
    # its internal codes only follow the alphabetical order.
    # ES: Un factor sin los valores de jamovi (una columna de texto) se lee por
    # sus etiquetas: sus códigos internos solo siguen el orden alfabético.
    read <- function(column) {
        column <- jmvcore::toNumeric(column)
        if (!is.numeric(column))
            column <- suppressWarnings(as.numeric(as.character(column)))
        as.numeric(column)
    }
    x <- vapply(statements, function(v) read(data[[v]]), numeric(nrow(data)))
    matrix(x, ncol = length(statements))
}

# -----------------------------------------------------------------------------
# .tl_check_ranks()
#
# Rows of data of one block that give a strict order (three different values),
# that have ties and that are incomplete. Ranks given within a block never tie,
# so ties usually mean that the block is not the one that was administered.
# ES: Filas de datos de un bloque con orden estricto (tres valores distintos),
# con empates e incompletas. Los rangos dados dentro de un bloque nunca
# empatan, así que los empates suelen indicar que el bloque no es el que se
# aplicó.
# -----------------------------------------------------------------------------
.tl_check_ranks <- function(data, block) {
    if (is.null(data) || nrow(data) == 0 || !all(block %in% names(data)))
        return(list(ordered = NA_integer_, tied = NA_integer_, incomplete = NA_integer_))
    x <- .tl_read_ranks(data, block)
    incomplete <- rowSums(is.na(x)) > 0
    tied <- !incomplete & (x[, 1] == x[, 2] | x[, 1] == x[, 3] | x[, 2] == x[, 3])
    list(ordered = sum(!incomplete & !tied), tied = sum(tied), incomplete = sum(incomplete))
}

# -----------------------------------------------------------------------------
# .tl_design_code()
#
# R code that declares the same design for ThurMod. ThurMod numbers the
# statements and names each comparison i<x>i<y> in the order of the block, so
# the statements are listed in the order of the blocks and the numbers are
# sorted within each block.
# ES: Código R que declara el mismo diseño para ThurMod. ThurMod numera las
# afirmaciones y nombra cada comparación i<x>i<y> según el orden del bloque,
# por eso las afirmaciones se listan en el orden de los bloques y los números se
# ordenan dentro de cada bloque.
# -----------------------------------------------------------------------------
.tl_design_code <- function(design) {
    used <- design$blocks[design$usable, , drop = FALSE]
    s <- design$statements[match(unique(as.vector(t(used))), design$statements$statement), ,
                           drop = FALSE]
    quoted <- function(x) paste(vapply(x, function(v) encodeString(v, quote = "\""), character(1)),
                                collapse = ", ")
    wrap <- function(x) paste(strwrap(x, width = 62, exdent = 4), collapse = "\n")
    rows <- apply(used, 1, function(b) paste(sort(match(b, s$statement)), collapse = ", "))
    paste(c(
        "library(ThurMod)",
        "",
        wrap(paste0("statements <- c(", quoted(s$statement), ")")),
        wrap(paste0("traits <- c(", quoted(design$traits), ")")),
        wrap(paste0("itf <- c(", paste(match(s$trait, design$traits), collapse = ", "), ")")),
        wrap(paste0("direction <- c(", paste(s$direction, collapse = ", "), ")")),
        "blocks <- matrix(c(",
        paste0("    ", rows, c(rep(",", length(rows) - 1), "")),
        "), ncol = 3, byrow = TRUE)",
        "",
        "metablock(blocks)      # linked groups of blocks",
        if (design$type == "unlinked")
            "count.xblocks(blocks)  # extra blocks needed to link them all",
        "designA(blocks)        # design matrix of the comparisons"), collapse = "\n")
}
