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
# Helpers shared by the suite: HTML blocks, jamovi's palette and native
# notices, with the same behavior as in the author's other modules.
# ES: Ayudantes compartidos por la suite: bloques HTML, paleta de jamovi y
# avisos nativos, con el mismo comportamiento que en los otros módulos del
# autor.
# -----------------------------------------------------------------------------

# Drops empty and missing paragraphs.
# ES: Quita los párrafos vacíos o ausentes.
.tl_clean_text <- function(x) {
    x <- as.character(unlist(x))
    x[!is.na(x) & nzchar(trimws(x))]
}

# Names typed by the user are escaped before entering any HTML result.
# ES: Los nombres que escribe el usuario se escapan antes de entrar en HTML.
.tl_html_escape <- function(x) {
    x <- as.character(x)
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x <- gsub("\"", "&quot;", x, fixed = TRUE)
    x
}

# One HTML result: optional heading plus paragraphs.
# ES: Un resultado HTML: encabezado opcional y párrafos.
.tl_html_block <- function(title = NULL, text, paragraphs = TRUE, escape = TRUE, raw = FALSE) {

    if (isTRUE(raw)) {
        body <- paste(text, collapse = "\n")
    } else {
        parts <- .tl_clean_text(text)

        # A section heading stays even when its text is hidden (Reading
        # guides unticked).
        # ES: El encabezado de una sección se mantiene aunque su texto esté
        # oculto (Reading guides desmarcada).
        if (length(parts) == 0) {
            if (is.null(title) || !nzchar(title))
                return("")
            parts <- character(0)
        }

        p_style <- "margin: 0.15em 0 0.65em 0; line-height: 1.40;"
        maybe_escape <- if (isTRUE(escape)) .tl_html_escape else identity

        if (length(parts) == 0) {
            body <- ""
        } else if (isTRUE(paragraphs)) {
            body <- paste0("<p style=\"", p_style, "\">", maybe_escape(parts), "</p>", collapse = "\n")
        } else {
            body <- paste0("<p style=\"", p_style, "\">", maybe_escape(paste(parts, collapse = " ")), "</p>")
        }
    }

    if (!nzchar(body) && (is.null(title) || !nzchar(title)))
        return("")

    h_style <- "margin: 0.55em 0 0.50em 0; line-height: 1.25;"
    div_style <- "max-width: 7.25in; width: 100%; box-sizing: border-box; text-align: justify;"

    if (!is.null(title) && nzchar(title))
        body <- paste0("<h3 style=\"", h_style, "\">", .tl_html_escape(title), "</h3>\n", body)

    paste0("<div style=\"", div_style, "\">\n", body, "\n</div>")
}

# Bulleted or numbered list.
# ES: Lista con viñetas o numerada.
.tl_html_list <- function(items, ordered = FALSE, escape = TRUE) {
    parts <- .tl_clean_text(items)

    if (length(parts) == 0)
        return("")

    maybe_escape <- if (isTRUE(escape)) .tl_html_escape else identity
    tag <- if (isTRUE(ordered)) "ol" else "ul"
    li_style <- "margin: 0 0 0.30em 0; line-height: 1.40; text-align: justify;"
    list_style <- "margin: 0.15em 0 0.65em 0; padding-left: 1.35em;"

    items_html <- paste0("<li style=\"", li_style, "\">", maybe_escape(parts), "</li>", collapse = "\n")

    paste0("<", tag, " style=\"", list_style, "\">\n", items_html, "\n</", tag, ">")
}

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
