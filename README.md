<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="docs/logo/thurstonelab-logo-dark.svg">
    <img src="docs/logo/thurstonelab-logo.svg" alt="ThurstoneLab" width="560">
  </picture>
</p>

<p align="center">
  <a href="LICENSE"><img src="https://img.shields.io/badge/License-GPLv3%2B-blue.svg" alt="License: GPL v3 or later"></a>
  <a href="https://doi.org/10.5281/zenodo.25695449"><img src="https://zenodo.org/badge/DOI/10.5281/zenodo.25695449.svg" alt="DOI: 10.5281/zenodo.25695449"></a>
  <img src="https://img.shields.io/badge/version-1.2.0%20stable-4C9A5F" alt="Version 1.2.0, stable">
  <img src="https://img.shields.io/badge/built%20for-jamovi%2028.21-4A86E0" alt="Built for jamovi 28.21">
  <a href="https://github.com/ArchieJamDev/ThurstoneLab/actions/workflows/jamovi-check.yml"><img src="https://github.com/ArchieJamDev/ThurstoneLab/actions/workflows/jamovi-check.yml/badge.svg" alt="CI"></a>
  <img src="https://komarev.com/ghpvc/?username=ArchieJamDev-ThurstoneLab&label=views&color=lightgrey&style=flat" alt="Views">
</p>

> **A jamovi module for forced-choice questionnaires: plan one by simulation,
> declare which statements were ranked or compared together, estimate scores
> with their error and compare groups.**

> [!IMPORTANT]
> Version 1.2.0 is stable. It is installed [from this repository](#installation),
> because it is not in the jamovi Library. It gives no norms or cut-off scores.

The **[manual](docs/manual/ThurstoneLab-manual.md)**
([en español](docs/manual/ThurstoneLab-manual-es.md)) explains the data formats,
a worked example, every result, every option and every warning.

ThurstoneLab is part of the same suite as
[AssumptionsLab](https://github.com/ArchieJamDev/AssumptionsLab),
[EGAnetLab](https://github.com/ArchieJamDev/EGAnetLab),
[FiabilityLab](https://github.com/ArchieJamDev/FiabilityLab),
[MokkenLab](https://github.com/ArchieJamDev/MokkenLab),
[PLSsemLab](https://github.com/ArchieJamDev/PLSsemLab) and
[ItemSemanticLab](https://github.com/ArchieJamDev/ItemSemanticLab), and follows the same
idea: results come with a plain-language interpretation, the evidence behind it
and the next step to take.

---

## Contents

- [Why ThurstoneLab?](#why-thurstonelab)
- [Screenshots](#screenshots)
- [Analyses](#analyses)
- [Quick Start](#quick-start)
- [Preparing Your Data](#preparing-your-data)
- [Methodological Philosophy](#methodological-philosophy)
- [Limits](#limits)
- [Installation](#installation)
- [Example Datasets](#example-datasets)
- [Testing](#testing)
- [For Developers](#for-developers)
- [What Each Version Added](#what-each-version-added)
- [Contributing](#contributing)
- [Citation](#citation)
- [License & Author](#license--author)
- [Resumen en español](#resumen-en-español)

---

## Why ThurstoneLab?

In a forced-choice questionnaire a person ranks the statements of a block
instead of rating each one. If all the statements of a block are equally
desirable, it is harder to look good on everything at once.

The price is in the scores. Counting how often each trait is chosen gives
**ipsative** scores: when one trait goes up another goes down by construction,
so the counts do not compare persons. Thurstonian IRT models (Brown &
Maydeu-Olivares, 2011) can turn the same ranks into scores that do, but only if
the software knows the design: which statements formed each block, which trait
each one measures and in which direction. None of that is in the columns of the
data, and a wrong block still produces numbers.

ThurstoneLab starts there:

- **The design is declared by clicking or as text.** Blocks of two, three or
  four, linked or not. The panel shows only the way that you choose. In the boxes, each
  statement is placed once, in the positive or the reverse-keyed list of its trait, and
  the panel names at once a statement that is in two lists.
- **Mistakes show early.** Each block is checked against the declaration and
  against the answers in the data; a value that a rank cannot have is counted and never
  read as an order. When the blocks are generated in the order of the columns, a
  column that looks like a forgotten statement keeps its place, marked
  *(no trait)*, so it does not shift the blocks after it. A design with ties is
  not called ready for estimation.
- **The design is drawn.** A block map and a comparison matrix show what is
  compared with what.
- **Scores come with their error.** The Thurstonian IRT model gives each person
  a score and a standard error per trait. A solution that cannot be used gives no
  scores, even if it fits well, and the report says why.
- **The report explains it.** Key findings, an interpretation with its sources,
  a methods paragraph and the R code that repeats the analysis with
  [ThurMod](https://CRAN.R-project.org/package=ThurMod) and
  [lavaan](https://CRAN.R-project.org/package=lavaan).

---

## Screenshots

The module in jamovi with simulated questionnaires: the comparison between
groups in English, and the rest in Spanish.

<p align="center">
  <img src="docs/screenshots/demo.gif" width="100%" alt="ThurstoneLab demo">
</p>

<p align="center">
  <img src="docs/screenshots/groups-en.png" width="100%" alt="Blocks that work differently between two groups">
</p>

<table width="100%">
  <tr>
    <td align="center" width="50%">
      <img src="docs/screenshots/declare-block-map.png" width="100%" alt="Declaring the traits and the block map">
      <p><em>Each statement in its trait, and the block map</em></p>
    </td>
    <td align="center" width="50%">
      <img src="docs/screenshots/comparison-matrix.png" width="100%" alt="Comparison matrix">
      <p><em>Comparison matrix: what was compared with what</em></p>
    </td>
  </tr>
  <tr>
    <td align="center" width="50%">
      <img src="docs/screenshots/desirability.png" width="100%" alt="Desirability within the blocks">
      <p><em>Desirability within the blocks</em></p>
    </td>
    <td align="center" width="50%">
      <img src="docs/screenshots/choice-proportions.png" width="100%" alt="Proportions of the choices">
      <p><em>Proportions of the choices</em></p>
    </td>
  </tr>
  <tr>
    <td align="center" width="50%">
      <img src="docs/screenshots/loadings.png" width="100%" alt="Standardized loadings">
      <p><em>Standardized loadings with their intervals</em></p>
    </td>
    <td align="center" width="50%">
      <img src="docs/screenshots/observed-expected.png" width="100%" alt="Observed and expected correlations">
      <p><em>Observed and expected correlations of the comparisons</em></p>
    </td>
  </tr>
  <tr>
    <td align="center" width="50%">
      <img src="docs/screenshots/score-precision.png" width="100%" alt="Distribution and precision of the scores">
      <p><em>Distribution of the scores and precision of each trait</em></p>
    </td>
    <td align="center" width="50%">
      <img src="docs/screenshots/classical-scores.png" width="100%" alt="Classical and Thurstonian scores">
      <p><em>Classical and Thurstonian scores and correlations</em></p>
    </td>
  </tr>
</table>

---

## Analyses

Both are in **Thurstone Lab › Forced Choice**.

### Thurstonian Forced-Choice

| Result | Question it answers |
|---|---|
| **Key findings** | What was declared, how did it fit and what needs correcting? |
| **Design, blocks and balance** | Is each block right, and do its answers fit it? |
| **Block map and comparison matrix** | What was compared with what? |
| **Choices** | Is there a comparison in which almost everyone agrees? |
| **Desirability** | Which blocks have statements of very different desirability? |
| **Model fit** | Does the model reproduce the choices? |
| **Comparison of models** | Does another model explain them as well? |
| **Trait correlations** | How are the traits related, apart from the format? |
| **Loadings** | Does each statement measure its trait, in its direction? |
| **Mean utilities** | How much does each statement attract, apart from the traits? |
| **Residuals** | Which blocks does the model reproduce worst? |
| **Scores, precision and profile** | How sure are we of the score of each person? |
| **Precision along the trait** | At which scores does the questionnaire measure well? |
| **Invariance between groups and DIF** | Do the blocks work the same in every group? |
| **Differences between groups in the traits** | How much do the groups differ? |
| **Classical and Thurstonian scores** | How much does ordinary scoring change the order and the correlations? |
| **Methods paragraph and R code** | How is this analysis reported and repeated? |
| **Syntax for Mplus** | How is the same model written for Mplus? It is text only and off by default; the module never runs Mplus. |

The model and the scores are estimated only with **Estimate the model and the
scores**, which is off by default. ThurMod writes the model and lavaan estimates
it, with ULSMV or WLSMV. The comparison of models covers latent means,
unrestricted thresholds and Thurstone's cases II, III and V. The scores use the
module's own code, because `get.scores()` of ThurMod 1.1.20 departs from the
estimated model; the comparison is in [`validation/`](validation/).

**Desirability** is typed in an editor with numbered lines, and so is a design
written as text. To compare groups, put a nominal variable in **Groups to
compare**; its first level is the reference. At least 200 persons per group are
required and 500 or more are advisable.

### Simulation and Sample Size

It needs no data. You declare a design and the values that you assume, and it
simulates persons who follow the model.

| Question | What it gives |
|---|---|
| **What reliability can this design reach?** | The reliability of each trait, and the blocks needed for a target |
| **How many persons do I need?** | Usable solutions, error, bias and coverage in 100 simulated samples of each size, with a verdict under your own targets |
| **Blocks of two, three or four?** | The same number of statements in each size, linked or not, compared by the minutes that they take |

It also gives three plots, a methods paragraph, the design as text for the main
analysis and R code that simulates a synthetic sample. The assumed loadings
decide the result, and it says nothing about validity: see the
[manual](docs/manual/ThurstoneLab-manual.md#10-simulation-and-sample-size).

<table width="100%">
  <tr>
    <td align="center" width="50%" valign="top">
      <img src="docs/screenshots/simulation-sample-size.png" width="100%" alt="Results by sample size">
      <p><em>Results by sample size</em></p>
    </td>
    <td align="center" width="50%" valign="top">
      <img src="docs/screenshots/simulation-designs.png" width="100%" alt="Comparison of designs">
      <p><em>Comparison of designs</em></p>
    </td>
  </tr>
</table>

<details>
<summary>The panel and the reachable reliability</summary>
<p align="center"><img src="docs/screenshots/simulation-panel.png" width="100%" alt="Simulation and Sample Size panel"></p>
</details>

### The report

The interface and the report follow jamovi's language, in English or Spanish.
The **interpretations** change with your data and are always shown, with a
suggested decision at the end. The **help**, a fixed text that explains each
table and plot, is on at first; untick **Help (fixed text)** for a shorter report.

---

## Quick Start

With the bundled example, once the module is [installed](#installation):

1. Open **⋮** → **Open** → **Data Library** → **Thurstone Lab** and choose the
   simulated blocks of three.
2. Open **Thurstone Lab › Forced Choice › Thurstonian Forced-Choice**.
3. In the box of each trait, place the statements of one letter (A, B or C):
   the names without `_r` in **Positive statements**, the names with `_r` in
   **Reverse-keyed statements**.
4. Press **Generate blocks in order**.

The table of blocks must show 10 blocks, each with 1,000 valid rows and
**Correct** in the last column. If a statement shows *(no trait)*, place it
in its trait. If a block says **Ties: check these three statements**, its
statements were not ranked together.

5. Tick **Estimate the model and the scores**. In the example 1 is the first
   choice, so leave **Most preferred statement** as it is.

The estimation took about 12 seconds on a Linux server and 43 seconds on a
Windows PC, with identical results. Expect χ²(372) = 382, CFI = .998, RMSEA = .005 and reliabilities of .64, .66 and
.64.

---

## Preparing Your Data

One row per person. The columns depend on how the blocks were answered. For a
person who prefers statement 2 of a block of three, then 1, then 3:

| Format | Columns per block | That person |
|---|---|---|
| The rank of each statement | one per statement | 2, 1, 3 |
| The statement in each place | one per statement | 2, 1, 3 |
| Paired comparisons (1–2, 1–3, 2–3) | one per pair | 0, 1, 1 (or 2, 1, 1) |
| The most and the least preferred | 2 | 2, 3 |
| Only the most preferred | 1 | 2 |

The boxes read ranks. For the other formats and for linked blocks, declare the
design as text. The first two formats look alike and are not the same, and the
data do not reveal the mistake: see the
[manual](docs/manual/ThurstoneLab-manual.md#2-preparing-the-data).

**Say which number is the first choice.** If the highest rank marks the preferred
statement in your data, change **Most preferred statement**. A wrong coding gives
the same fit and reverses every score. Persons with a missing or impossible answer
in any block are left out of the estimation and counted.

---

## Methodological Philosophy

1. **Show the design before the model.** A model of a wrong block looks as
   convincing as the right one.
2. **Both sides of a decision.** Comparisons of opposite direction help to
   recover the level of each trait, but can make a statement easier to
   recognize as undesirable. The interpretation states both.
3. **Explain, then report.** Interpretations in plain language, with their
   sources.
4. **Transparent failure.** A wrong block keeps its row and says what to
   correct.

---

## Limits

What it does not do:

- **One block size per analysis.** Blocks of different sizes cannot be mixed.
- **Comparing groups has limits.** It needs the complete order of each block,
  it does not say which statement causes a difference and it does not correct the
  saved scores for blocks that work differently.
- **Very large designs are not estimated.** Up to 90 comparisons (30 blocks of three or 15
  of four), or 60 when the answers leave comparisons unknown. Above that it shows the design,
  the answers and the R code, and says so. The design's comparisons multiplied by the groups
  cannot pass 300, and it scores up to 20,000 persons.
- **The simulation assumes complete ranks**, without missing answers or groups,
  and does not simulate designs of more than 120 comparisons.
- **It does not measure desirability.** It uses the values that you enter.
- **It gives no norms or cut-off scores.** The scores are relative to your sample.
- **It needs jamovi 28.21 or later**, the version in which it has been tested.
- **The manual has not been tried with persons outside the project.**

What no Thurstonian model can promise:

- **Scores that compare persons depend on the design.** With few traits and only
  positive statements they can stay partly ipsative, even if the model fits well
  (Brown & Maydeu-Olivares, 2011; Bürkner et al., 2019).
- **Mixing directions has a cost.** A reverse-keyed statement is easier to
  recognize as undesirable (Jansen & Schulze, 2024).

---

## Installation

ThurstoneLab is installed from this repository; it is not in the jamovi Library. It needs
jamovi 28.21 or later. Version 1.2.0 has a
[release](https://github.com/ArchieJamDev/ThurstoneLab/releases/tag/v1.2.0) with its notes, and it is
archived in Zenodo ([10.5281/zenodo.25695449](https://doi.org/10.5281/zenodo.25695449)).

### With the compiled module

1. Sign in to GitHub and open the latest successful run of
   [Build the jamovi module](https://github.com/ArchieJamDev/ThurstoneLab/actions/workflows/build-jmo.yml).
2. Under **Artifacts**, download the one of your system and unzip it:
   `ThurstoneLab-jmo-windows`, `ThurstoneLab-jmo-macos-arm64` (Apple chips),
   `ThurstoneLab-jmo-macos-x64` (Intel) or `ThurstoneLab-jmo-linux-x64`.
3. In jamovi, open **⋮** → **Modules** → **Install from file** and choose the
   `.jmo`.
4. The **Thurstone Lab** menu appears in the Analyses ribbon.

A second menu entry, **Simulation and Sample Size**, needs no data.
The builds are for jamovi 28.21 (R 4.6). On macOS only the calculations have been tested, not
the window. A `.jmo` works only with the R version it
was built for. If jamovi says that the module needs to be updated, build it from
source.

### From source

```r
install.packages("jmvtools", repos = c("https://repo.jamovi.org", "https://cran.r-project.org"))
jmvtools::install()   # from the repository root, with jamovi installed
```

---

## Example Datasets

All open from **⋮** → **Open** → **Data Library** → **Thurstone Lab**.

| Dataset | Persons | Use it for |
|---|---|---|
| Simulated blocks of three | 1,000 | The Quick Start: declare, estimate and score |
| Simulated blocks in two groups | 1,200 | Invariance, DIF and differences in the traits |
| Real HEXACO-60, versions 1 to 4 (Li et al., 2025) | 536 to 549 each | Practice with real answers: six traits, 20 blocks of three |

Columns, steps, expected results, source and licence of the real data:
[`data/README.md`](data/README.md).

---

## Testing

Every push and pull request runs
[`jamovi-check.yml`](.github/workflows/jamovi-check.yml): the
`tests/testthat/` suite (small designs solved by hand, unfinished
declarations, ties, missing ranks, accented and symbol names, recovery of
simulated parameters, unusable solutions, the Spanish report) and
[`validation/`](validation/), which compares the designs, the estimation and the
scores with ThurMod and lavaan.

[`build-jmo.yml`](.github/workflows/build-jmo.yml) compiles the module for Windows, macOS
and Linux with jamovi 28.21, on every push to `main` and every pull request that changes it,
and runs the same suite with the R and the packages of that jamovi.

With simulated data, the 95% intervals of the scores hold the true value about 95
times in 100, and about 94 when unknown comparisons had to be completed.

With the public answers of 2,166 persons to four versions of a HEXACO-60
questionnaire in blocks of three (Li et al., 2025), the module gave scores in
three. In the fourth it withheld them, because two traits could not be told apart.

---

## For Developers

- [ARCHITECTURE.md](ARCHITECTURE.md): how the module is built and why.
- [DEVELOPER_GUIDE.md](DEVELOPER_GUIDE.md): workflow, testing and releases.
- [CODE_STYLE.md](CODE_STYLE.md): conventions for R, YAML and texts.
- [docs/Bibliography.md](docs/Bibliography.md): the references behind the
  interpretation.

```r
jmvtools::prepare()                   # regenerate .h.R files from the YAML
testthat::test_dir("tests/testthat")  # run the tests
source("validation/design_equivalence.R")  # compare with ThurMod
```

---

## What Each Version Added

| Phase | Content | Version |
|---|---|---|
| 1 | Declaration and preview of the block design | 0.1.0 |
| 2 | Estimation of the Thurstonian model and its fit | 0.2.0 |
| 3 | Scores with their standard errors | 0.2.0 |
| 4 | Other data formats and block sizes, comparison of models, manual | 1.0.0 |
| 5 | Precision along the trait and comparison between groups (invariance and DIF) | 1.0.0 |
| 6 | Simulation, sample size and syntax for Mplus | 1.1.0 |
| 7 | Checked ranks, more honest errors and group comparisons, limits of size | 1.2.0 (current) |

See [NEWS.md](NEWS.md) for what changed in each version.

---

## Contributing

Bug reports and ideas are welcome. Please read
[CONTRIBUTING.md](CONTRIBUTING.md) first.

---

## Citation

Citation metadata is in [CITATION.cff](CITATION.cff) (GitHub's **Cite this
repository** button uses it).

> Chacón Chacón, A. D. L. (2026). *ThurstoneLab: A jamovi module for
> Thurstonian forced-choice measurement* (Version 1.2.0) [Computer software].
> Zenodo. https://doi.org/10.5281/zenodo.25695449

If you report the estimation, cite ThurMod and lavaan too:

> Jansen, M. T. *ThurMod: Thurstonian CFA and Thurstonian IRT modeling*
> (Version 1.1.20) [R package]. https://CRAN.R-project.org/package=ThurMod

> Rosseel, Y. (2012). lavaan: An R package for structural equation modeling.
> *Journal of Statistical Software, 48*(2), 1–36.
> https://doi.org/10.18637/jss.v048.i02

The sources cited on this page:

> Brown, A., & Maydeu-Olivares, A. (2011). Item response modeling of
> forced-choice questionnaires. *Educational and Psychological Measurement,
> 71*(3), 460–502. https://doi.org/10.1177/0013164410375112

> Bürkner, P.-C., Schulte, N., & Holling, H. (2019). On the statistical and
> practical limitations of Thurstonian IRT models. *Educational and
> Psychological Measurement, 79*(5), 827–854.
> https://doi.org/10.1177/0013164419832063

> Jansen, M. T., & Schulze, R. (2024). Linear factor analytic Thurstonian
> forced-choice models: Current status and issues. *Educational and
> Psychological Measurement, 84*(4), 660–690.
> https://doi.org/10.1177/00131644231205011

> Li, M., Zhang, B., Li, L., Sun, T., & Brown, A. (2025). Mixed-keying or
> desirability-matching in the construction of forced-choice measures?
> *Organizational Research Methods, 28*(2), 296–329.
> https://doi.org/10.1177/10944281241229784

The full list is in
[docs/Bibliography.md](docs/Bibliography.md).

---

## License & Author

ThurstoneLab is released under the [GNU General Public License](LICENSE), version 3
or later (GPL-3.0-or-later).

**Arquímedes De León Chacón Chacón**: Psychologist · Data Scientist ·
Research Methodologist. Project Founder and Lead Developer.
Universidad Católica Andrés Bello (UCAB), Caracas, Venezuela.
[ORCID](https://orcid.org/0000-0002-7014-7513)

Copyright © 2026 Arquímedes De León Chacón Chacón

---

## Resumen en español

**ThurstoneLab** es un módulo de jamovi para cuestionarios de elección forzada,
en los que la persona ordena o elige las afirmaciones de un bloque en lugar de
valorar cada una. La versión 1.2.0 es estable y se instala desde este repositorio,
porque no está en la biblioteca de jamovi. Está
archivada en Zenodo ([10.5281/zenodo.25695449](https://doi.org/10.5281/zenodo.25695449)). El [manual](docs/manual/ThurstoneLab-manual-es.md) explica los datos,
un ejemplo, los resultados, las opciones y los avisos.

**Para qué sirve.** Contar cuántas veces se elige cada rasgo da puntuaciones
ipsativas, que no comparan personas. Los modelos TRI thurstonianos (Brown y
Maydeu-Olivares, 2011) pueden dar puntuaciones que sí las comparan, pero
necesitan saber qué afirmaciones formaron cada bloque, qué rasgo mide cada una y
en qué dirección. Un bloque mal declarado también produce números, así que
ThurstoneLab empieza por ahí.

**Qué hace la versión 1.2.0:**

- Declara el diseño con cajas o como texto, con bloques de dos, tres o cuatro,
  enlazados o no.
- Lee rangos, afirmaciones en orden, comparaciones pareadas, elecciones de más y
  menos y elección única.
- Revisa cada bloque y sus respuestas, y dibuja el mapa de bloques y la matriz de
  comparaciones.
- Con **Estimar el modelo y las puntuaciones** (desactivada por defecto) da el
  ajuste, las correlaciones entre rasgos, las cargas, las utilidades medias y las
  puntuaciones con su error estándar, que se pueden guardar en los datos. Si la
  solución no se puede usar, no da puntuaciones y dice por qué.
- Compara el modelo con medias latentes, umbrales libres y los casos II, III y V
  de Thurstone.
- Interpreta los resultados con sus fuentes y da un párrafo de métodos y el
  código R equivalente, en español o inglés según el idioma de jamovi. La ayuda
  de texto fijo se puede ocultar; las interpretaciones se muestran siempre.
- Muestra la precisión a lo largo de cada rasgo y compara grupos: invarianza,
  funcionamiento diferencial de los bloques y diferencias en los rasgos.
- Escribe la sintaxis para Mplus, como texto. Nunca ejecuta Mplus.
- Con **Simulación y tamaño muestral**, sin datos, planifica un cuestionario: la
  fiabilidad alcanzable, el tamaño de muestra y la comparación de bloques de dos,
  tres y cuatro.

**Datos.** Una fila por persona. Con las cajas, una columna por afirmación con el
rango que recibió dentro de su bloque; los demás formatos se declaran con el
diseño como texto. Indique en **Afirmación preferida** qué número es la primera
elección: una codificación equivocada ajusta igual e invierte las puntuaciones.

**Instalación.** Necesita jamovi 28.21 o posterior, la versión en la que se ha
probado. Con la sesión de GitHub
iniciada, abra la última ejecución correcta de
[Build the jamovi module](https://github.com/ArchieJamDev/ThurstoneLab/actions/workflows/build-jmo.yml),
descargue el archivo de su sistema (`ThurstoneLab-jmo-windows`, `-macos-arm64` para
chips de Apple, `-macos-x64` para Intel o `-linux-x64`), descomprímalo y, en jamovi, use
**⋮** → **Módulos** → **Instalar desde archivo**. Está compilado para jamovi 28.21. En
macOS solo se han probado los cálculos, no la ventana.

**Para practicar.** Incluye dos cuestionarios simulados (uno con dos grupos) y
cuatro reales del HEXACO-60 (Li et al., 2025; 536 a 549 personas cada uno). El
primero es de 30 afirmaciones, tres rasgos
y 1000 personas, descrito en [`data/README.md`](data/README.md). Coloque
en cada rasgo las afirmaciones de su letra, las que terminan en `_r` en la lista
de inversas, y pulse **Generar bloques en orden**: deben salir 10 bloques
correctos. Active después **Estimar el modelo y las puntuaciones**; tardó unos
12 segundos en un servidor Linux y 43 en un PC con Windows, con resultados
idénticos.

**Límites.** Un solo tamaño de bloque por análisis y sin baremos ni puntos de
corte. Estima hasta 90 comparaciones (30 bloques de tres o 15 de cuatro), o 60 si las
respuestas dejan comparaciones sin conocer; las comparaciones por el número de grupos no
pueden pasar de 300, y puntúa hasta 20 000 personas. La comparación entre grupos necesita el orden completo de cada bloque y al
menos 200 personas por grupo. La simulación supone rangos completos y no dice
nada sobre la validez. Con pocos rasgos y solo
afirmaciones positivas las puntuaciones pueden quedar en parte ipsativas aunque
el modelo ajuste bien.

**Comprobado.** Con datos simulados y con las respuestas públicas de 2166
personas a cuatro versiones del HEXACO-60: dio puntuaciones en tres y las retuvo
en la cuarta, porque no se distinguían dos rasgos.
