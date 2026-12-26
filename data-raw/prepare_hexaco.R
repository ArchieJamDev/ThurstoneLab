# -----------------------------------------------------------------------------
# Build the four real example datasets (HEXACO-60 in blocks of three).
# ES: Construir los cuatro conjuntos de datos reales (HEXACO-60 en bloques de tres).
#
# Source: R package autoFC 1.0.0.1100, GPL (>= 3), with the responses of
#   Li, M., Zhang, B., Li, L., Sun, T., & Brown, A. (2025). Mixed-keying or
#   desirability-matching in the construction of forced-choice measures?
#   Organizational Research Methods, 28(2), 296-329.
#   https://doi.org/10.1177/10944281241229784
# Items: Ashton, M. C., & Lee, K. (2009). The HEXACO-60. Journal of Personality
#   Assessment, 91(4), 340-345. Only the item numbers are used, not their text.
#
# Usage, from the repository root:
#   Rscript data-raw/prepare_hexaco.R path/to/autoFC/data
# where the folder holds the .rda files of the source package.
#
# Each of the four versions has its own 20 blocks. One column per statement with
# its rank in the block: 1 = most like me, 3 = least like me. The name gives the
# block, the trait, the item number and, with _r, a reverse-keyed statement.
# The persons who answered no block are left out.
# -----------------------------------------------------------------------------

folder <- commandArgs(trailingOnly = TRUE)[1]
for (object in c("MOLE_data", "FC_blocks", "FC_item_info"))
    load(file.path(folder, paste0(object, ".rda")))

short <- c(honestyhumility = "H", emotionality = "E", extraversion = "X",
           agreeableness = "A", conscientiousness = "C", openness = "O")
answers <- MOLE_data[rowSums(is.na(MOLE_data[, 1:40])) == 0, ]

for (g in 1:4) {
    most_least <- as.matrix(answers[answers$Group == paste0("FC", g), 1:40])
    items <- as.vector(t(matrix(FC_blocks[[g]], ncol = 3, byrow = TRUE)))
    stopifnot(setequal(items, 1:60))
    ranks <- matrix(2L, nrow(most_least), 60)
    for (b in 1:20) for (p in 1:3) {
        ranks[most_least[, 2 * b - 1] == p, 3 * (b - 1) + p] <- 1L
        ranks[most_least[, 2 * b] == p, 3 * (b - 1) + p] <- 3L
    }
    stopifnot(all(vapply(1:20, function(b) all(rowSums(ranks[, 3 * b - 2:0]) == 6), logical(1))))
    out <- data.frame(id = seq_len(nrow(ranks)), ranks)
    names(out)[-1] <- sprintf("b%02d_%s%02d%s", rep(1:20, each = 3),
        short[as.character(FC_item_info$factor[items])], items,
        ifelse(FC_item_info$keying[items] < 0, "_r", ""))
    utils::write.csv(out, file.path("data", sprintf("thurstonelab_hexaco_v%d.csv", g)), row.names = FALSE)
}
