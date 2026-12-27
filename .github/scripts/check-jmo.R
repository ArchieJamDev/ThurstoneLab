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
# Checks a built .jmo with the R and the packages that jamovi bundles.
# ES: Comprueba un .jmo ya compilado con el R y los paquetes que trae jamovi.
#
# 1. The .jmo has the menu icons of jamovi/0000.yaml and was built with the R
#    version of jamovi, which rejects any other.
# 2. The test suite passes with the package inside the .jmo and the packages of
#    jamovi, not the latest ones from CRAN: it is what a person would run.
# ES: 1. El .jmo tiene los iconos de menú de jamovi/0000.yaml y se compiló con la
#    versión de R de jamovi, que rechaza cualquier otra.
# 2. La suite de pruebas pasa con el paquete que va dentro del .jmo y los paquetes de
#    jamovi, no los últimos de CRAN: es lo que ejecutaría una persona.
#
# Run / Ejecutar: <R of jamovi> --no-echo --no-restore -f .github/scripts/check-jmo.R
#   --args <file.jmo> <modules folder of jamovi> [library with testthat and withr]
# -----------------------------------------------------------------------------

args <- commandArgs(TRUE)
jmo <- normalizePath(args[1], "/", mustWork = TRUE)
bundled <- file.path(normalizePath(args[2], "/", mustWork = TRUE), c("base", "jmv"), "R")
extra <- args[-(1:2)]

folder <- tempfile("jmo")
utils::unzip(jmo, exdir = folder)
module <- file.path(folder, "ThurstoneLab")

yaml <- readLines("jamovi/0000.yaml", encoding = "UTF-8")
icons <- sub("^\\s+[^:]+:\\s*", "", grep("^\\s+[^:]+:\\s*\\S+\\.svg\\s*$", yaml, value = TRUE))
missing <- icons[!file.exists(file.path(module, icons))]
if (length(icons) == 0 || length(missing) > 0)
    stop("the .jmo lacks its menu icons: ", paste(missing, collapse = ", "))

# The module goes first; testthat and withr last, so they replace nothing of jamovi.
# ES: El módulo va primero; testthat y withr al final, para no sustituir nada de jamovi.
.libPaths(c(file.path(module, "R"), bundled[dir.exists(bundled)], .libPaths(), extra))
built <- sub(";.*", "", packageDescription("ThurstoneLab")$Built)
running <- paste("R", getRversion())
cat(sprintf("%s built with %s, checked with %s on %s\n", basename(jmo), built, running,
            R.version$platform))
if (built != running)
    stop("the .jmo was not built with the R version of jamovi")
for (name in c("lavaan", "ThurMod", "ggplot2", "jmvcore"))
    cat(sprintf("%s %s from %s\n", name, packageVersion(name), dirname(find.package(name))))

source(".github/scripts/run-tests.R")
