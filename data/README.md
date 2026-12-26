# ThurstoneLab example datasets

Two datasets ship with the module. In jamovi they appear under
**File › Open › Data Library › Thurstone Lab** once the module is installed. They
are simulated; [`data-raw/prepare_dataset.R`](../data-raw/prepare_dataset.R)
rebuilds them with fixed seeds.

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

The data show how the module works. They are not evidence of its validity.
Original to ThurstoneLab and distributed under its licence (GPL-3).
