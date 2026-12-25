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
# Equivalence of the design preview with ThurMod.
# ES: Equivalencia de la vista previa del diseño con ThurMod.
#
# 200 random designs of blocks of three, unlinked to fully linked. For each one
# the linked groups, the extra blocks needed and the comparisons must equal
# ThurMod's metablock(), count.xblocks() and i.name(). The equivalent R code of
# the report is also run, and must rebuild the same blocks. The script stops
# with an error at the first difference.
# ES: 200 diseños aleatorios de bloques de tres, desde sin enlazar hasta
# completamente enlazados. En cada uno, los grupos enlazados, los bloques
# adicionales necesarios y las comparaciones deben ser iguales a metablock(),
# count.xblocks() e i.name() de ThurMod. También se ejecuta el código R
# equivalente del informe, que debe reconstruir los mismos bloques. El script se
# detiene con un error en la primera diferencia.
#
# Run / Ejecutar: Rscript validation/design_equivalence.R
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({
    library(ThurstoneLab)
    library(ThurMod)
})
helper <- function(name) getFromNamespace(name, "ThurstoneLab")

set.seed(2026)
types <- character(0)
for (run in 1:200) {

    # Every statement appears once; extra blocks repeat statements.
    # ES: Cada afirmación aparece una vez; los bloques extra repiten.
    n_blocks <- sample(2:10, 1)
    n <- 3 * n_blocks
    blocks <- matrix(sample(n), ncol = 3)
    extra <- sample(0:4, 1)
    if (extra > 0)
        blocks <- rbind(blocks, t(replicate(extra, sample(n, 3))))
    blocks <- t(apply(blocks, 1, sort))
    blocks <- blocks[!duplicated(blocks), , drop = FALSE]

    itf <- rep(1:3, length.out = n)
    names <- sprintf("s%02d", seq_len(n))
    traits <- lapply(1:3, function(k) list(label = paste("Trait", k), vars = names[itf == k]))
    declared <- lapply(seq_len(nrow(blocks)), function(i)
        list(s1 = names[blocks[i, 1]], s2 = names[blocks[i, 2]], s3 = names[blocks[i, 3]]))
    design <- helper(".tl_design")(traits, character(0), declared)

    # Linked groups, as sets of statements.
    # ES: Grupos enlazados, como conjuntos de afirmaciones.
    ours <- lapply(split(seq_len(nrow(blocks)), design$groups), function(rows)
        sort(unique(as.vector(blocks[rows, ]))))
    theirs <- lapply(metablock(blocks), function(g) sort(unique(as.vector(g))))
    key <- function(groups) sort(vapply(groups, paste, character(1), collapse = "-"))
    stopifnot(identical(unname(key(ours)), unname(key(theirs))))

    # count.xblocks() assumes unlinked blocks, so only those are compared.
    # ES: count.xblocks() supone bloques sin enlazar; solo se comparan esos.
    if (design$type == "unlinked")
        stopifnot(design$links_needed == count.xblocks(blocks))

    ours <- paste0("i", match(design$pairs$a, names), "i", match(design$pairs$b, names))
    stopifnot(setequal(ours, i.name(blocks)))

    env <- new.env()
    code <- sub("^library.*$", "", strsplit(helper(".tl_design_code")(design), "\n")[[1]])
    eval(parse(text = code), env)
    rebuilt <- matrix(env$statements[env$blocks], ncol = 3)
    declared_names <- matrix(names[blocks], ncol = 3)
    stopifnot(identical(t(apply(rebuilt, 1, sort)), t(apply(declared_names, 1, sort))),
              identical(env$traits[env$itf], paste("Trait", itf[match(env$statements, names)])))
    types <- c(types, design$type)
}
print(table(types))
cat("Design preview equal to ThurMod", as.character(utils::packageVersion("ThurMod")),
    "in", length(types), "designs.\n")
