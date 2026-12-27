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
# Texts of the report: named placeholders, Markdown and the Spanish catalog.
# ES: Textos del informe: marcadores con nombre, Markdown y el catálogo en español.
# -----------------------------------------------------------------------------

helper <- function(name) getFromNamespace(name, "ThurstoneLab")

test_that("the values go to their placeholder, whatever the names have", {
    fill <- helper(".tl_fill")
    expect_identical(fill("{b} of {a}", a = 3L, b = "x"), "x of 3")
    expect_identical(fill("{trait}: {n}%", trait = c("A", "B"), n = 1:2), c("A: 1%", "B: 2%"))
    expect_identical(fill("{first} and {second}", first = "{second} {first}", second = "$first"),
                     "{second} {first} and $first")
    expect_identical(fill("{n} persons", n = 100000L), "100000 persons")
    expect_identical(helper(".tl_num")(c(0.125, NA), 2), sprintf("%.2f", c(0.125, NA)))
})

test_that("a name typed by the user never becomes format", {
    escape <- helper(".tl_md_escape")
    expect_identical(escape("a*b_c [d] `e`"), "a\\*b\\_c \\[d\\] \\`e\\`")
    expect_identical(escape("<b> & &lt;"), "&lt;b> &amp; &amp;lt;")
    expect_identical(escape(c("# one", "- two", "3. three")), c("\\# one", "\\- two", "3\\. three"))
    expect_identical(helper(".tl_md_list")(c("a", "b"), ordered = TRUE), "1. a\n2. b")
})

test_that("every translation has the placeholders of its original", {
    file <- testthat::test_path("..", "..", "jamovi", "i18n", "es.po")
    skip_if_not(file.exists(file))
    lines <- readLines(file, encoding = "UTF-8")
    at <- grep('^msgid ".+"$', lines)
    at <- at[grepl('^msgstr ".+"$', lines[at + 1])]
    expect_gt(length(at), 500)
    find <- function(pattern, x) lapply(regmatches(x, gregexpr(pattern, x)), sort)
    for (pattern in c("[{][A-Za-z]+[}]", "%([.][0-9])?[sdf%]"))
        expect_identical(find(pattern, lines[at + 1]), find(pattern, lines[at]))
    # More than one value: with names, so that their order can change.
    # ES: Más de un valor: con nombre, para que su orden pueda cambiar.
    expect_identical(lines[at][lengths(find("%([.][0-9])?[sdf]", lines[at])) > 1], character(0))
})

# Only the source tree has these files. ES: Solo el código fuente tiene estos archivos.
source_lines <- function(...) {
    file <- testthat::test_path("..", "..", ...)
    skip_if_not(file.exists(file))
    readLines(file, encoding = "UTF-8")
}

test_that("every source of jamovi is in the bibliography, and the others are marked", {
    refs <- source_lines("jamovi", "00refs.yaml")
    value <- function(field) gsub("^ +[a-z]+: *'?|'$", "", grep(paste0("^        ", field, ":"), refs, value = TRUE))
    known <- paste(sub(",.*$", "", value("author")), value("year"))
    page <- grep("^(\u2020 )?[^ ]+, .*\\([0-9]{4}\\)", source_lines("docs", "Bibliography.md"), value = TRUE)
    listed <- paste(sub("^(\u2020 )?([^,]+),.*$", "\\2", page), sub("^.*?\\(([0-9]{4})\\).*$", "\\1", page, perl = TRUE))
    marked <- startsWith(page, "\u2020")
    expect_gt(length(known), 10)
    expect_setequal(listed[!marked], known)
    expect_length(intersect(listed[marked], known), 0)
})

test_that("every source that the report names is in the references of jamovi", {
    refs <- source_lines("jamovi", "00refs.yaml")
    field <- function(name) gsub("^ +[a-z]+: *'?|'$", "", grep(paste0("^        ", name, ":"), refs, value = TRUE))
    known <- paste(sub(",.*$", "", field("author")), field("year"))
    text <- paste(c(source_lines("R", "texts.R"), source_lines("R", "help-texts.R")), collapse = "\n")
    found <- regmatches(text, gregexpr("[A-Z][^ ,()]+( & [^ ,()]+| et al\\.)?, [0-9]{4}", text))[[1]]
    named <- unique(paste(sub("( &| et al|,).*$", "", found), sub("^.*, ", "", found)))
    expect_gt(length(named), 5)
    expect_length(setdiff(named, known), 0)
})

test_that("the licence, the version and the minimum versions agree in every file", {
    description <- source_lines("DESCRIPTION")
    version <- sub("^Version: ", "", grep("^Version: ", description, value = TRUE))
    expect_true("License: GPL (>= 3)" %in% description)
    expect_true("license: \"GPL-3.0-or-later\"" %in% source_lines("CITATION.cff"))
    expect_true(any(grepl("\"license\": \"gpl-3.0-or-later\"", source_lines(".zenodo.json"), fixed = TRUE)))
    for (package in c("ThurMod", "lavaan"))
        expect_true(any(grepl(sprintf("^    %s \\(>= ", package), description)), info = package)
    module <- source_lines("jamovi", "0000.yaml")
    expect_true(paste("version:", version) %in% module)
    least <- sub("^minApp: ([0-9]+\\.[0-9]+)\\..*$", "\\1", grep("^minApp:", module, value = TRUE))
    expect_true(any(grepl(paste("needs jamovi", least, "or later"), source_lines("README.md"), fixed = TRUE)))
    expect_true(any(grepl(sprintf("^# ThurstoneLab %s \\([0-9]{4}-[0-9]{2}-[0-9]{2}\\)$", version),
                          source_lines("NEWS.md"))))
})
