# ThurstoneLab example datasets

Six datasets ship with the module: two simulated and four with real answers. In jamovi they appear under
**File › Open › Data Library › Thurstone Lab** once the module is installed.

## Simulated

[`data-raw/prepare_dataset.R`](../data-raw/prepare_dataset.R) rebuilds them with fixed
seeds.

| File | Rows × columns | Use it for |
|---|---|---|
| `thurstonelab_blocks3.csv` | 1,000 × 31 | Declaring traits, direction and blocks of three; estimating the model and the scores |
| `thurstonelab_groups.csv` | 1,200 × 32 | Comparing two groups |

| Columns | Content |
| --- | --- |
| `id` | Simulated person |
| `s01_A_r` ... `s30_C` | Rank of the statement within its block: 1 = most preferred, 3 = least preferred. The letter is the trait (A, B or C); `_r` marks a reverse-keyed statement |

Blocks follow the order of the columns: `s01_A_r`, `s02_B` and `s03_C` are
block 1, and so on. Each block has one statement of each trait and one of the
three is reverse-keyed.

To try it: in the box of each trait, place the statements of its
letter without `_r` in **Positive statements** and the ones with `_r` in
**Reverse-keyed statements**, then press **Generate blocks in order** and tick
**Estimate the model and the scores**. The estimation takes from ten seconds to a minute, depending on the computer.
The traits were simulated without correlation and with loadings between .45 and
.85 in absolute value.

`thurstonelab_groups.csv` has the same statements and blocks, plus `group`, with 600
persons in A and 600 in B. In B, the mean of trait A is 0.5 higher and its standard
deviation is 1.2, and `s13_A`, in block 5, is preferred more often than its trait
explains. To try it, declare it in the same way and put `group` in **Groups to
compare**.

The simulated data show how the module works. They are not evidence of its validity.
They are original to ThurstoneLab and distributed under its licence
(GPL-3.0-or-later).

## Real: HEXACO-60 in blocks of three

2,166 persons answered one of four forced-choice versions of the HEXACO-60: 60 statements
of six traits in 20 blocks of three. Each version groups the statements in its own way, so
each has its own file and they are not stacked.

| File | Persons | What to expect |
| --- | --- | --- |
| `thurstonelab_hexaco_v1.csv` | 542 | Scores; CFI = .825, RMSEA = .028, reliabilities .59 to .68 |
| `thurstonelab_hexaco_v2.csv` | 539 | **No scores**: two traits cannot be told apart (H and X, r = -.83). CFI = .824, RMSEA = .028 |
| `thurstonelab_hexaco_v3.csv` | 549 | Scores; CFI = .798, RMSEA = .028, reliabilities .50 to .67 |
| `thurstonelab_hexaco_v4.csv` | 536 | Scores; CFI = .885, RMSEA = .024, reliabilities .56 to .72; two unique variances are kept at .05 |

**Columns.** `id` and one column per statement with its rank in the block: 1 = most like
me, 3 = least like me. In `b09_C32_r`, `b09` is the block, `C` the trait, `32` the number
of the item in the HEXACO-60 and `_r` marks a reverse-keyed item. The columns are in the
order of the blocks. The traits are H honesty-humility, E emotionality, X extraversion,
A agreeableness, C conscientiousness and O openness. The text of the items is not included.

**To try it**, put in the box of each trait the columns with its letter (the one after the
block number), those ending in `_r` in **Reverse-keyed statements**; press **Generate
blocks in order** and tick **Estimate the model and the scores**. Each version takes about
half a minute on a Linux server, and more on an ordinary computer. These are real data and
the fit is modest: with about three persons per free parameter, read the results as an
exercise, not as a study of the HEXACO.

**Source and licence.** The responses are distributed in the R package
[autoFC](https://CRAN.R-project.org/package=autoFC) 1.0.0.1100 (Li, Sun & Zhang),
licensed GPL (>= 3). [`data-raw/prepare_hexaco.R`](../data-raw/prepare_hexaco.R) rebuilds
the files from it. The only changes are the layout (ranks instead of most and least
preferred), the column names and leaving out the persons who answered nothing. Cite:

- Li, M., Zhang, B., Li, L., Sun, T., & Brown, A. (2025). Mixed-keying or
  desirability-matching in the construction of forced-choice measures? *Organizational
  Research Methods, 28*(2), 296–329. https://doi.org/10.1177/10944281241229784
- Ashton, M. C., & Lee, K. (2009). The HEXACO-60: A short measure of the major dimensions
  of personality. *Journal of Personality Assessment, 91*(4), 340–345.
  https://doi.org/10.1080/00223890902935878
