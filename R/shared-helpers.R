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
# Helpers shared by the suite: Markdown texts, jamovi's palette and native
# notices, with the same behavior as in the author's other modules.
# ES: Ayudantes compartidos por la suite: textos Markdown, paleta de jamovi y
# avisos nativos, con el mismo comportamiento que en los otros módulos del
# autor.
# -----------------------------------------------------------------------------

# Drops empty and missing paragraphs.
# ES: Quita los párrafos vacíos o ausentes.
.tl_clean_text <- function(x) {
    x <- as.character(unlist(x))
    x[!is.na(x) & nzchar(trimws(x))]
}

# -----------------------------------------------------------------------------
# Markdown for jamovi's Text results. jamovi gives the font, the width and the
# colors, also in its dark theme, so no style is set here. Characters that
# Markdown would read as format are escaped, because the names that the user
# types can hold any of them.
# ES: Markdown para los resultados Text de jamovi. jamovi pone la letra, el ancho
# y los colores, también en su tema oscuro, así que aquí no se fija ningún estilo.
# Se escapan los caracteres que Markdown leería como formato, porque los nombres
# que escribe el usuario pueden llevar cualquiera de ellos.
# -----------------------------------------------------------------------------
.tl_md_escape <- function(x) {
    x <- gsub("\\", "\\\\", as.character(x), fixed = TRUE)
    x <- gsub("([*_~`\\[\\]|])", "\\\\\\1", x, perl = TRUE)
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub("\r?\n", " ", x, perl = TRUE)
    x <- sub("^(\\s*)([0-9]+)([.)])", "\\1\\2\\\\\\3", x, perl = TRUE)
    sub("^(\\s*)([-+#>])", "\\1\\\\\\2", x, perl = TRUE)
}

.tl_md_strong <- function(x) paste0("**", .tl_md_escape(x), "**")

# `items` are already Markdown.
# ES: `items` ya son Markdown.
.tl_md_list <- function(items, ordered = FALSE) {
    if (length(items) == 0)
        return("")
    paste0(if (ordered) paste0(seq_along(items), ". ") else "- ", items, collapse = "\n")
}

# Blocks apart from each other by a blank line; empty ones are left out.
# ES: Bloques separados por una línea en blanco; los vacíos se omiten.
.tl_md_join <- function(...) paste(Filter(nzchar, c(...)), collapse = "\n\n")

# -----------------------------------------------------------------------------
# .tl_fill() / .tl_num()
#
# Puts the values in a translated text with named placeholders, "{n} blocks of
# {size}", so that a translator sees what each one is and can change their order.
# Any text with more than one value is written so. As sprintf(), it accepts
# vectors and gives one text per element. jmvcore::format() reads the text again
# after each value, so the braces of a name typed by the user are protected.
# ES: Pone los valores en un texto traducido con marcadores con nombre, para que
# quien traduce vea qué es cada uno y pueda cambiar su orden. Así se escribe todo
# texto con más de un valor. Como sprintf(), admite vectores y da un texto por
# elemento. jmvcore::format() relee el texto después de cada valor, por lo que se
# protegen las llaves de los nombres que escribe el usuario.
# -----------------------------------------------------------------------------
.tl_fill <- function(text, ...) {
    values <- lapply(list(...), function(x) gsub("{", "\u0001", as.character(x), fixed = TRUE))
    if (any(lengths(values) == 0))
        return(character(0))
    filled <- do.call(mapply, c(list(FUN = jmvcore::format, text), values,
                                list(USE.NAMES = FALSE)))
    gsub("\u0001", "{", filled, fixed = TRUE)
}

.tl_num <- function(x, digits) sprintf("%.*f", as.integer(digits), as.numeric(x))

# n colors from the palette chosen in jamovi's settings, or NULL. `type` is
# "fill" for areas and "color", darker, for points and lines.
# ES: n colores de la paleta elegida en los ajustes de jamovi, o NULL. `type` es
# "fill" para áreas y "color", más oscuro, para puntos y líneas.
.tl_plot_series_palette <- function(n, theme = NULL, type = "fill") {
    n <- max(1L, as.integer(n))
    pal <- if (is.list(theme) && !is.null(theme$palette)) theme$palette else "jmv"
    colors <- tryCatch(jmvcore::colorPalette(n = n, pal = pal, type = type),
                       error = function(e) NULL)
    if (is.null(colors) || length(colors) < n)
        return(NULL)
    colors
}

# Native jamovi notice next to the result named `near`, so a table or plot
# keeps its place and says why something is missing.
# ES: Aviso nativo de jamovi junto al resultado `near`, para que una tabla o
# gráfico conserve su sitio y explique qué falta.
.tl_notice <- function(self, near, content, error = TRUE, before = FALSE) {
    items <- self$results$items
    names_now <- vapply(items, function(item) item$name, character(1))
    base <- paste0(near, "Notice")
    name <- base
    k <- 1
    while (name %in% names_now) {
        k <- k + 1
        name <- paste0(base, k)
    }
    notice <- jmvcore::Notice$new(
        self$options,
        name = name,
        type = if (isTRUE(error)) jmvcore::NoticeType$ERROR else jmvcore::NoticeType$WARNING,
        content = paste(content, collapse = " "))
    pos <- match(near, names_now)
    index <- if (is.na(pos)) 1 else if (isTRUE(before)) pos else pos + 1
    self$results$insert(index, notice)
    invisible(notice)
}

# Names of up to `width` characters stay in one line of a table ("Trait 1"): their
# spaces do not break. Longer names can break, so that the table fits the page.
# ES: Los nombres de hasta `width` caracteres quedan en una línea de la tabla
# ("Rasgo 1"): sus espacios no se cortan. Los más largos sí pueden cortarse, para que
# la tabla quepa en la página.
.tl_keep <- function(x, width = 20) {
    short <- !is.na(x) & nchar(x) <= width
    x[short] <- gsub(" ", "\u00a0", x[short], fixed = TRUE)
    x
}
