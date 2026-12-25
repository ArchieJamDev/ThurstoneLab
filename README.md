<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="docs/logo/thurstonelab-logo-dark.svg">
    <img src="docs/logo/thurstonelab-logo.svg" alt="ThurstoneLab" width="560">
  </picture>
</p>

<p align="center">
  <a href="LICENSE"><img src="https://img.shields.io/badge/License-GPLv3-blue.svg" alt="License: GPL v3"></a>
  <img src="https://img.shields.io/badge/status-prototype%200.2.0-E6AC40" alt="Status: prototype 0.2.0">
  <img src="https://img.shields.io/badge/built%20for-jamovi%2028.21-4A86E0" alt="Built for jamovi 28.21">
  <a href="https://github.com/ArchieJamDev/ThurstoneLab/actions/workflows/jamovi-check.yml"><img src="https://github.com/ArchieJamDev/ThurstoneLab/actions/workflows/jamovi-check.yml/badge.svg" alt="CI"></a>
  <img src="https://komarev.com/ghpvc/?username=ArchieJamDev-ThurstoneLab&label=views&color=lightgrey&style=flat" alt="Views">
</p>

> **A jamovi module for forced-choice questionnaires: declare which statements
> were ranked together, see what your design can compare, and estimate scores
> with their error.**

> [!IMPORTANT]
> Version 0.2.0 is a prototype. It reads complete ranks of unlinked blocks of
> three, it has been checked with simulated data only, and it is not in the
> jamovi Library.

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
- [Analysis](#analysis)
- [Quick Start](#quick-start)
- [Preparing Your Data](#preparing-your-data)
- [Methodological Philosophy](#methodological-philosophy)
- [Limits](#limits)
- [Installation](#installation)
- [Example Dataset](#example-dataset)
- [Testing](#testing)
- [For Developers](#for-developers)
- [Roadmap](#roadmap)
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

- **The design is declared by clicking.** Each statement is placed once, in the
  positive or the reverse-keyed list of its trait. The blocks are generated in
  order or chosen from drop-downs.
- **Mistakes show early.** Each block is checked against the declaration and
  against the ranks in the data. When the blocks are generated in order, a column
  that holds the ranks 1, 2 and 3 but is in no trait keeps its place, marked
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

<p align="center">
  <img src="docs/screenshots/design.png" width="100%" alt="Traits, blocks of three and key findings in jamovi">
</p>
<p align="center"><em>The bundled example: traits and blocks on the left, key findings and checks on the right</em></p>

<p align="center">
  <img src="docs/screenshots/block-map.png" width="70%" alt="Block map">
</p>
<p align="center"><em>Block map: each number is a block, the color is the trait and a triangle is a reverse-keyed statement</em></p>

<p align="center">
  <img src="docs/screenshots/scores.png" width="70%" alt="Scores of each trait and their distribution">
</p>
<p align="center"><em>Scores of the bundled example, in Spanish: reliability and distribution of each trait; the shading is one typical standard error to each side of the mean</em></p>

---

## Analysis

**Thurstone Lab › Forced Choice › Thurstonian Forced-Choice**

| Result | Question it answers |
|---|---|
| **Key findings** | What is declared, and what has to be corrected? |
| **Design** | How many comparisons are there, and are the blocks linked? |
| **Blocks** | Is each block complete, and do its ranks in the data give a strict order? |
| **Balance of the statements** | How often does each statement appear, and with which traits does it compete? |
| **Block map** | Which statements were ranked together, and which ones join blocks? |
| **Comparison matrix** | Which statements, and which traits, are never compared? |
| **Interpretation** | What do linking and direction mean for the scores? |
| **Model fit** | Does the model reproduce the choices, with degrees of freedom corrected for redundant comparisons? |
| **Trait correlations** | How are the traits related, apart from the format? |
| **Loadings** and their plot | Which statements measure their trait, and in the declared direction? |
| **Thresholds** (optional) | How often is each statement preferred to its rivals? |
| **Scores** and their plot | How precise are the scores of each trait? They can be saved to the data with their standard errors |
| **Methods paragraph** | How is this analysis reported? |
| **R code** | How are the same design and estimation written with ThurMod and lavaan? |

The results from **Model fit** to **Methods paragraph** appear only with
**Estimate the model and the scores**, which is off by default. ThurMod writes the
model and lavaan estimates it, with ULSMV or WLSMV. The scores use the module's
own code, because `get.scores()` of ThurMod 1.1.20 departs from the estimated
model; the comparison is in [`validation/`](validation/).

The interface and the report follow jamovi's language, in English or Spanish.
Reading guides are optional and off by default.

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

The table of blocks must show 10 blocks, each with 1,000 rows in strict order
and **Correct** in the last column. If a statement shows *(no trait)*, place it
in its trait. If a block says **Ties: check these three statements**, its
statements were not ranked together.

5. Tick **Estimate the model and the scores**. In the example 1 is the first
   choice, so leave **Most preferred statement** as it is.

The estimation takes from ten seconds to a minute, depending on the computer.
Expect χ²(372) = 382, CFI = .998, RMSEA = .005 and reliabilities of .64, .66 and
.64.

---

## Preparing Your Data

One row per person and one column per statement. Each column holds the rank that
its statement received **within its block**. With two blocks of three:

| person | A1 | B1 | C1 | A2 | B2 | C2 |
|---|---|---|---|---|---|---|
| 1 | 1 | 3 | 2 | 2 | 1 | 3 |
| 2 | 2 | 1 | 3 | 1 | 3 | 2 |

Person 1 ranked A1 first, C1 second and B1 third in the first block. If the
columns follow the order of the questionnaire, the blocks can be generated in
one click.

**Say which number is the first choice.** If 3 marks the preferred statement in
your data, change **Most preferred statement**. The data cannot reveal a wrong
coding: the fit is the same and every score comes out reversed. Persons without
a strict order in every block are left out of the estimation and counted.

| Format | Version 0.2.0 |
|---|---|
| Blocks of three, one column per statement with its rank within the block (1, 2, 3) | ✅ |
| A statement ranked again in another block (one column per block and statement) | 🗓 Planned |
| Paired comparisons, most/least choices | 🗓 Planned |
| Blocks of other sizes | 🗓 Planned |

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

What this version does not do:

- **It has not been tried with real questionnaires.** The checks use data
  simulated with the same model that is fitted. They show that the estimation
  works, not that the model suits your questionnaire.
- **It does not judge desirability.** The interpretation reminds you to balance
  each block, but the module does not measure how desirable a statement is.
- **It gives no norms or cut-off scores.** The scores are relative to your sample
  and your design.

What no Thurstonian model can promise:

- **Scores that compare persons depend on the design.** With few traits and only
  positive statements they can stay partly ipsative, even if the model fits well
  (Brown & Maydeu-Olivares, 2011; Bürkner et al., 2019).
- **Mixing directions has a cost.** A reverse-keyed statement is easier to
  recognize as undesirable (Jansen & Schulze, 2024).

---

## Installation

ThurstoneLab has no release yet and is not in the jamovi Library.

### Test build (Windows)

1. Sign in to GitHub and open the latest successful run of
   [Build the jamovi module](https://github.com/ArchieJamDev/ThurstoneLab/actions/workflows/build-jmo.yml).
2. Under **Artifacts**, download `ThurstoneLab-jmo-windows` and unzip it.
3. In jamovi, open **⋮** → **Modules** → **Install from file** and choose the
   `.jmo`.
4. The **Thurstone Lab** menu appears in the Analyses ribbon.

The build is for jamovi 28.21 (R 4.6). A `.jmo` works only with the R version it
was built for. If jamovi says that the module needs to be updated, build it from
source.

### From source

```r
install.packages("jmvtools", repos = c("https://repo.jamovi.org", "https://cran.r-project.org"))
jmvtools::install()   # from the repository root, with jamovi installed
```

---

## Example Dataset

**Simulated forced-choice blocks of three** (1000 persons, 30 statements, three
traits, ten blocks) opens from **⋮** → **Open** → **Data Library** →
**Thurstone Lab**. Its columns and the steps to declare it are in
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
A pull request that changes the module also compiles it for Windows.

In the bundled example, the 95% intervals of the scores hold the simulated value
95.1% of the time.

The module was also tried by hand with that example in jamovi 28.21 for Windows
and Linux; the block design, in 2.7.4 for Linux too.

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

## Roadmap

| Phase | Content | Status |
|---|---|---|
| 1 | Declaration and preview of the block design | ✅ Prototype, 0.1.0 |
| 2 | Estimation of the Thurstonian model and its fit | ✅ Prototype, 0.2.0 |
| 3 | Scores with their standard errors | ✅ Prototype, 0.2.0 |
| 4 | Other data formats and block sizes | 🗓 Planned |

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
> Thurstonian forced-choice measurement* (Version 0.2.0) [Computer software].
> https://github.com/ArchieJamDev/ThurstoneLab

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

The full list is in
[docs/Bibliography.md](docs/Bibliography.md).

---

## License & Author

ThurstoneLab is released under the [GNU General Public License v3.0](LICENSE).

**Arquímedes De León Chacón Chacón**: Psychologist · Data Scientist ·
Research Methodologist. Project Founder and Lead Developer.
Universidad Católica Andrés Bello (UCAB), Caracas, Venezuela.
[ORCID](https://orcid.org/0000-0002-7014-7513)

Copyright © 2026 Arquímedes De León Chacón Chacón

---

## Resumen en español

**ThurstoneLab** es un módulo de jamovi para cuestionarios de elección forzada,
en los que la persona ordena las afirmaciones de un bloque en lugar de valorar
cada una. La versión 0.2.0 es un prototipo: declara y revisa el diseño, estima el
modelo TRI thurstoniano y da puntuaciones por rasgo con su error estándar. Solo
se ha comprobado con datos simulados y no está en la biblioteca de jamovi.

**Para qué sirve.** Contar cuántas veces se elige cada rasgo da puntuaciones
ipsativas, que no comparan personas. Los modelos TRI thurstonianos (Brown y
Maydeu-Olivares, 2011) pueden dar puntuaciones que sí las comparan, pero
necesitan saber qué afirmaciones formaron cada bloque, qué rasgo mide cada una y
en qué dirección. Un bloque mal declarado también produce números, así que
ThurstoneLab empieza por ahí.

**Qué hace la versión 0.2.0:**

- Cada afirmación se arrastra una sola vez a la caja de su rasgo, a la lista de
  positivas o a la de inversas. Los bloques de tres se forman a mano o con
  **Generar bloques en orden**.
- Revisa cada bloque (afirmaciones repetidas, sin declarar o ausentes) y sus
  rangos en los datos (orden estricto, empates y filas incompletas). Al generar
  los bloques en orden, una columna con los rangos 1, 2 y 3 que no está en ningún
  rasgo conserva su sitio, marcada «(sin rasgo)», y no desplaza los demás bloques.
- Dibuja el mapa de bloques y la matriz de comparaciones.
- Con **Estimar el modelo y las puntuaciones** (desactivada por defecto) da el
  ajuste corregido, las correlaciones entre rasgos, las cargas y las puntuaciones
  con su error estándar y fiabilidad, que se pueden guardar en los datos. Si la
  solución no se puede usar, no da puntuaciones y dice por qué.
- Interpreta los resultados con sus fuentes y da un párrafo de métodos y el
  código R equivalente, con ThurMod y lavaan.
- Muestra el panel y el informe en español o inglés, según el idioma de jamovi.

**Datos.** Una fila por persona y una columna por afirmación, con el rango (1, 2
o 3) que recibió dentro de su bloque. Indique en **Afirmación preferida** si la
primera elección es el 1 o el 3: los datos no revelan una codificación
equivocada, que invierte todas las puntuaciones. Todavía no lee comparaciones pareadas,
elecciones de más y menos, bloques de otro tamaño ni afirmaciones repetidas en
varios bloques.

**Instalación.** Aún no hay una versión publicada. Con la sesión de GitHub
iniciada, abra la última ejecución correcta de
[Build the jamovi module](https://github.com/ArchieJamDev/ThurstoneLab/actions/workflows/build-jmo.yml),
descargue `ThurstoneLab-jmo-windows`, descomprímalo y, en jamovi, use **⋮** →
**Módulos** → **Instalar desde archivo**. Está compilado para jamovi 28.21 en
Windows.

**Para practicar.** Incluye un cuestionario simulado de 30 afirmaciones, tres
rasgos y 1000 personas, descrito en [`data/README.md`](data/README.md). Coloque
en cada rasgo las afirmaciones de su letra, las que terminan en `_r` en la lista
de inversas, y pulse **Generar bloques en orden**: deben salir 10 bloques
correctos. Active después **Estimar el modelo y las puntuaciones**; tarda entre
diez segundos y un minuto, según el equipo.

**Límites.** Las puntuaciones son relativas a la muestra y al diseño, sin baremos
ni puntos de corte. Con pocos rasgos y solo afirmaciones positivas pueden quedar
en parte ipsativas aunque el modelo ajuste bien.

**Lo siguiente.** Probarlo con datos reales y leer otros formatos y tamaños de
bloque.
