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
