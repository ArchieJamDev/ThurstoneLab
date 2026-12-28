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
# Runs one validation script and keeps what it prints in validation/results/, with the
# command and the versions, so that every figure of the documentation can be traced.
# ES: Ejecuta un script de validación y guarda lo que imprime en validation/results/,
# con el comando y las versiones, para poder rastrear cada cifra de la documentación.
#
# Run / Ejecutar: Rscript validation/record.R <script> [arguments / argumentos]
#   Example / Ejemplo: Rscript validation/record.R partial_formats 40
# -----------------------------------------------------------------------------

args <- commandArgs(TRUE)
stopifnot(length(args) > 0, file.exists(file.path("validation", paste0(args[1], ".R"))))
threads <- c("OPENBLAS_NUM_THREADS=1", "OMP_NUM_THREADS=1")
begin <- Sys.time()
out <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"), c(file.path("validation", paste0(args[1], ".R")), args[-1]),
    stdout = TRUE, stderr = "", env = threads))
status <- attr(out, "status")
version <- function(name) paste(name, utils::packageVersion(name))
header <- c(
    paste("# Rscript", paste(c(file.path("validation", paste0(args[1], ".R")), args[-1]), collapse = " ")),
    paste0("# ", format(begin, "%Y-%m-%d", tz = "UTC"), ", ", paste(c(
        paste("R", getRversion()), vapply(c("ThurstoneLab", "ThurMod", "lavaan"), version, character(1)),
        R.version$platform), collapse = ", ")),
    sprintf("# %.0f minutes with %d processors", as.numeric(Sys.time() - begin, units = "mins"),
            parallel::detectCores()), "")
if (!is.null(status))
    stop("the script failed with status ", status, "; nothing was saved")
file <- file.path("validation", "results", paste0(args[1], ".txt"))
writeLines(c(header, out), file)
cat("Saved in", file, "\n")
