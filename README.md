<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="docs/logo/thurstonelab-logo-dark.svg">
    <img src="docs/logo/thurstonelab-logo.svg" alt="ThurstoneLab" width="560">
  </picture>
</p>

<p align="center">
  <a href="LICENSE"><img src="https://img.shields.io/badge/License-GPLv3-blue.svg" alt="License: GPL v3"></a>
  <img src="https://img.shields.io/badge/status-prototype-E6AC40" alt="Status: prototype">
  <a href="https://github.com/ArchieJamDev/ThurstoneLab/actions/workflows/jamovi-check.yml"><img src="https://github.com/ArchieJamDev/ThurstoneLab/actions/workflows/jamovi-check.yml/badge.svg" alt="CI"></a>
</p>

> **A jamovi module for forced-choice questionnaires: declare which statements
> were ranked together, see what your design can compare, and estimate scores
> with their error.**

> [!IMPORTANT]
> Version 0.2.0 is a prototype. It reads complete ranks of unlinked blocks of
> three, and it has been checked with simulated data only.

ThurstoneLab is part of the same suite as
[AssumptionsLab](https://github.com/ArchieJamDev/AssumptionsLab),
[EGAnetLab](https://github.com/ArchieJamDev/EGAnetLab),
[FiabilityLab](https://github.com/ArchieJamDev/FiabilityLab),
[MokkenLab](https://github.com/ArchieJamDev/MokkenLab) and
[PLSsemLab](https://github.com/ArchieJamDev/PLSsemLab), and follows the same
idea: results come with a plain-language interpretation, the evidence behind it
and the next step to take.

---

## Contents

- [Why ThurstoneLab?](#why-thurstonelab)
- [Screenshots](#screenshots)
- [Analysis](#analysis)
- [Supported Data](#supported-data)
- [Methodological Philosophy](#methodological-philosophy)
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
instead of rating each one. Thurstonian IRT models (Brown & Maydeu-Olivares,
2011) can turn those ranks into scores that compare persons, but only if the
software knows the design: which statements formed each block, what trait each
one measures and in which direction. None of that is in the columns of the
data, and a wrong block still produces numbers.

ThurstoneLab starts there:

- **The design is declared by clicking.** One box per trait, with a list for
  its positive statements and another for its reverse-keyed ones, and a list of blocks that can be filled in order.
- **Mistakes show early.** Each block is checked against the declaration and
  against the ranks in the data.
- **The design is drawn.** A block map and a comparison matrix show what is
  compared with what.
- **Scores come with their error.** The Thurstonian IRT model gives each person a
  score and a standard error per trait. A solution that cannot be used gives no
  scores, even if it fits well.

---

## Screenshots

<p align="center">
  <img src="docs/screenshots/design.png" width="100%" alt="Traits, blocks of three and key findings in jamovi">
</p>
<p align="center">
  <img src="docs/screenshots/block-map.png" width="70%" alt="Block map">
</p>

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

The interface and the report follow jamovi's language, in English or Spanish.
Reading guides are optional and off by default.

---

## Supported Data

| Data | 0.2.0 |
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

## Installation

There is no release yet. A `.jmo` for Windows is attached to each run of the
[build workflow](.github/workflows/build-jmo.yml), in the **Actions** tab. In
jamovi, open **⋮** → **Modules** → **Install from file** and choose the `.jmo`.

The build is for the current jamovi (28.21, R 4.6). A `.jmo` works only with the
R version it was built for: if jamovi says that
the module needs to be updated, build it from source:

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

The panel was also tried in jamovi 28.21 for Linux; the block design, in 2.7.4
too.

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
| 3 | Scores and their precision | ✅ Prototype, 0.2.0 |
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

**ThurstoneLab** es un módulo de jamovi para cuestionarios de elección forzada.
La versión 0.2.0 es un prototipo: declara y revisa el diseño, estima el modelo
IRT thurstoniano y da puntuaciones por rasgo con su error estándar, que se pueden
guardar en los datos. Solo se ha comprobado con datos simulados.

Se arrastra cada afirmación una sola vez a la caja de su rasgo, a la lista de
positivas o a la de inversas, y se forman los bloques de tres, a mano o con **Generar bloques en orden**. El módulo
revisa cada bloque (afirmaciones repetidas, sin declarar o ausentes), comprueba
los rangos en los datos (orden estricto, empates, filas incompletas) y dibuja el
mapa de bloques y la matriz de comparaciones. El informe interpreta el enlace
entre bloques, la dirección de las afirmaciones, el ajuste, las cargas y las
puntuaciones, y da un párrafo de métodos y el código R equivalente. Si la
solución no se puede usar, no da puntuaciones y dice por qué.

Los datos deben tener una columna por afirmación con el rango (1, 2 o 3) que
recibió dentro de su bloque. Incluye un conjunto de datos simulado para
practicar, descrito en [`data/README.md`](data/README.md).
