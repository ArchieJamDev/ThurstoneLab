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
# .tl_read_text()
#
# Design written as text, one line per trait and one per block:
#   Extraversion: talkative, sociable, -quiet     a trait; "-" = reverse-keyed
#   talkative, curious, tidy                      a block
# Commas, semicolons and tabs separate the statements, so a block can be pasted
# from a spreadsheet. Empty lines and lines that begin with # are skipped.
# ES: Diseño escrito como texto, una línea por rasgo ("nombre: afirmaciones", con
# "-" delante de las inversas) y una por bloque. Comas, puntos y comas y
# tabulaciones separan las afirmaciones, así que un bloque se puede pegar desde
# una hoja de cálculo. Se saltan las líneas vacías y las que empiezan por #.
#
# Output: list(traits, blocks) in the shape of the `traits` option and of
#   .tl_read_blocks(), and `unread`, the lines of a trait without statements.
# -----------------------------------------------------------------------------
.tl_read_text <- function(text) {
    lines <- trimws(unlist(strsplit(paste(text, collapse = "\n"), "[\r\n]+")))
    lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
    split <- function(x) {
        parts <- trimws(unlist(strsplit(x, "[,;\t]")))
        parts[nzchar(parts)]
    }
    is_trait <- grepl(":", lines, fixed = TRUE)
    traits <- list()
    unread <- character(0)
    for (line in lines[is_trait]) {
        label <- trimws(sub(":.*$", "", line))
        found <- split(sub("^[^:]*:", "", line))
        if (length(found) == 0 || !nzchar(label)) {
            unread <- c(unread, line)
            next
        }
        reverse <- grepl("^[-\u2212\u2013]", found)
        names <- trimws(sub("^[-\u2212\u2013]", "", found))
        old <- traits[[label]]
        traits[[label]] <- list(label = label, vars = c(old$vars, as.list(names[!reverse])),
                                reversed = c(old$reversed, as.list(names[reverse])))
    }
    declared <- unlist(lapply(traits, function(t) c(t$vars, t$reversed)))
    blocks <- lapply(lines[!is_trait], function(line) {
        found <- split(line)
        # The sign is not needed in a block, but it does no harm.
        # ES: El signo no hace falta en un bloque, pero no estorba.
        plain <- trimws(sub("^[-\u2212\u2013]", "", found))
        ifelse(!found %in% declared & plain %in% declared, plain, found)
    })
    list(traits = unname(traits), blocks = blocks, unread = unread)
}

# -----------------------------------------------------------------------------
# .tl_read_values()
#
# One value per statement, written as text: "statement, value" or "statement:
# value" in each line, or two columns pasted from a spreadsheet.
# ES: Un valor por afirmación, escrito como texto: "afirmación, valor" o
# "afirmación: valor" en cada línea, o dos columnas pegadas de una hoja de
# cálculo.
#
# Output: list(values (named), unread = lines without a number).
# -----------------------------------------------------------------------------
.tl_read_values <- function(text) {
    lines <- trimws(unlist(strsplit(paste(text, collapse = "\n"), "[\r\n]+")))
    lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
    # "name:", as the button writes it, still waits for its value.
    # ES: "nombre:", como lo escribe el botón, todavía espera su valor.
    lines <- lines[!endsWith(lines, ":")]
    # The last separator: a name may hold a colon, and a value a decimal comma.
    # ES: El último separador: un nombre puede tener dos puntos, y un valor una
    # coma decimal.
    pattern <- "^(.*?)(?:\\s*[:;=\t,]\\s*|\\s+)(-?[0-9]+(?:[.,][0-9]+)?)$"
    good <- grepl(pattern, lines, perl = TRUE)
    values <- as.numeric(sub(",", ".", sub(pattern, "\\2", lines[good], perl = TRUE), fixed = TRUE))
    names(values) <- trimws(sub(pattern, "\\1", lines[good], perl = TRUE))
    list(values = values, unread = lines[!good])
}

# -----------------------------------------------------------------------------
# .tl_read_blocks()
#
# Input: blocks - the `blocks` option (list of s1, s2, s3, s4) or a list of names
#   (.tl_read_text()); size - statements per block, the same in all.
# Output: character matrix, one row per block and `size` columns; NA where no
#   statement was chosen. The attribute `long` marks the blocks with more
#   statements than that.
# ES: Salida: matriz de texto, una fila por bloque y `size` columnas; NA donde no
#   se eligió afirmación. El atributo `long` marca los bloques con más
#   afirmaciones que esas.
# -----------------------------------------------------------------------------
.tl_read_blocks <- function(blocks, size = 3) {
    pick <- function(value)
        if (is.null(value) || length(value) == 0 || is.na(value[1]) || !nzchar(value[1]))
            NA_character_ else as.character(value[1])
    cells <- lapply(blocks, function(b) {
        if (is.list(b))
            b <- lapply(paste0("s", seq_len(size)), function(slot) b[[slot]])
        vapply(b, pick, character(1), USE.NAMES = FALSE)
    })
    out <- matrix(as.character(unlist(lapply(cells, function(x) x[seq_len(size)]))),
                  ncol = size, byrow = TRUE)
    attr(out, "long") <- lengths(cells) > size
    out
}

# -----------------------------------------------------------------------------
# .tl_block_status()
#
# One code per block: "empty", "long" (more statements than the declared size),
# "short" (a slot without statement), "repeated" (the same statement twice),
# "undeclared" (a statement in no trait), "single" (all the statements of one
# trait) or "ok". Only "ok" and "single" blocks can be
# compared and enter the rest of the preview.
# ES: Un código por bloque. Solo los bloques "ok" y "single" se pueden comparar
# y entran en el resto de la vista previa.
# -----------------------------------------------------------------------------
.tl_block_status <- function(blocks, statements) {
    long <- attr(blocks, "long")
    vapply(seq_len(nrow(blocks)), function(i) {
        b <- blocks[i, ]
        if (all(is.na(b))) "empty"
        else if (isTRUE(long[i])) "long"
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
# The comparisons implied by ranking each block: one per block of two, three per
# block of three and six per block of four.
# ES: Las comparaciones que implica ordenar cada bloque: una por bloque de dos,
# tres por bloque de tres y seis por bloque de cuatro.
# -----------------------------------------------------------------------------
.tl_pairs <- function(blocks, statements, block_no = seq_len(nrow(blocks))) {
    if (nrow(blocks) == 0)
        return(data.frame(block = integer(0), a = character(0), b = character(0),
                          between = logical(0), opposite = logical(0),
                          stringsAsFactors = FALSE))
    pairs <- do.call(rbind, lapply(seq_len(nrow(blocks)), function(i) {
        index <- utils::combn(ncol(blocks), 2)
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
# blocks that would join every group: each one joins at most as many groups as
# statements it has. It equals ThurMod::count.xblocks() for unlinked blocks; that function
# counts rows and does not discount the links a design already has.
# ES: Toda la vista previa en una lista. `links_needed` es el menor número de
# bloques adicionales que uniría todos los grupos: cada uno une como mucho tantos
# grupos como afirmaciones tiene. Coincide con ThurMod::count.xblocks() si los bloques no
# están enlazados; esa función cuenta filas y no descuenta los enlaces que el
# diseño ya tiene.
# -----------------------------------------------------------------------------
.tl_design <- function(traits, blocks, default_label = "Trait %d", size = 3) {

    read <- .tl_read_statements(traits, default_label)
    statements <- read$table
    all_blocks <- .tl_read_blocks(blocks, size)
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
         blocks = all_blocks, size = size, status = status,
         usable = usable, pairs = pairs, groups = groups, n_groups = n_groups, type = type,
         links_needed = max(0L, as.integer(ceiling((n_groups - 1) / (size - 1)))), never = as.character(never))
}

# -----------------------------------------------------------------------------
# .tl_design_code()
#
# R code that declares the same design for ThurMod. ThurMod numbers the
# statements and names each comparison i<x>i<y> in the order of the block, so
# the statements are listed in the order of the blocks and the numbers are
# sorted within each block; block_names keeps the order of the questionnaire.
# ES: Código R que declara el mismo diseño para ThurMod. ThurMod numera las
# afirmaciones y nombra cada comparación i<x>i<y> según el orden del bloque,
# por eso las afirmaciones se listan en el orden de los bloques y los números se
# ordenan dentro de cada bloque; block_names conserva el orden del cuestionario.
# -----------------------------------------------------------------------------
.tl_design_code <- function(design) {
    used <- design$blocks[design$usable, , drop = FALSE]
    s <- design$statements[match(unique(as.vector(t(used))), design$statements$statement), ,
                           drop = FALSE]
    quoted <- function(x) paste(vapply(x, function(v) encodeString(v, quote = "\""), character(1)),
                                collapse = ", ")
    wrap <- function(x) paste(strwrap(x, width = 62, exdent = 4), collapse = "\n")
    rows <- apply(used, 1, quoted)
    paste(c(
        "library(ThurMod)",
        "",
        wrap(paste0("statements <- c(", quoted(s$statement), ")")),
        wrap(paste0("traits <- c(", quoted(design$traits), ")")),
        wrap(paste0("itf <- c(", paste(match(s$trait, design$traits), collapse = ", "), ")")),
        wrap(paste0("direction <- c(", paste(s$direction, collapse = ", "), ")")),
        "block_names <- matrix(c(",
        paste0("    ", rows, c(rep(",", length(rows) - 1), "")),
        sprintf("), ncol = %d, byrow = TRUE)", ncol(used)),
        "# The number of each statement, sorted within its block",
        "blocks <- t(apply(block_names, 1, function(b) sort(match(b, statements))))",
        "",
        "metablock(blocks)      # linked groups of blocks",
        if (design$type == "unlinked")
            "count.xblocks(blocks)  # extra blocks needed to link them all",
        "designA(blocks)        # design matrix of the comparisons"), collapse = "\n")
}
