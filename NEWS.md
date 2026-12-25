# ThurstoneLab 0.1.0 (unreleased)

First prototype: declaration and preview of a forced-choice design. It does not
estimate models or scores.

* **Thurstonian Forced-Choice**, one analysis in the **Thurstone Lab** menu.
* **Traits and direction.** One box per trait with two lists, positive and
  reverse-keyed statements, so each statement is placed only once.
* **Blocks of three.** Written by hand or with *Generate blocks in order*, by
  the order of the columns or taking the traits in turns. The drop-downs offer
  only declared statements and show the trait of each one.
  A statement that seems forgotten (its column holds the ranks 1, 2 and 3 but
  it is in no trait) keeps its place in the block and is marked, so it does not
  shift the blocks after it.
* **Check of each block.** Repeated, missing or undeclared statements are named
  in the table with what to correct; the block is left out of the preview.
* **Check of the ranks.** Rows with a strict order, with ties and incomplete,
  for each block. Ties usually mean that the block is not the administered one,
  so the block is not marked as correct and the design is not called ready.
* **Block map** and **comparison matrix**.
* **Key findings, interpretation and R code** that declares the same design for
  ThurMod. Reading guides are optional and off by default.
* Interface and report in English and Spanish.
* Simulated example dataset: 30 statements of three traits in ten blocks.

Limits: blocks of three only, and one column per statement with its rank within
the block. A statement ranked again in another block, paired comparisons and
most/least choices cannot be read yet.
