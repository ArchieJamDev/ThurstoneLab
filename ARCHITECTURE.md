# ThurstoneLab Architecture

**Version:** 1.1 (2026-12-27: brought up to ThurstoneLab 1.2.0. Adopted from EGAnetLab's
ARCHITECTURE.md on 2026-12-25; sections 4, 6, 10, 11, 14 and 16 rewritten for
forced-choice designs)  
**Project:** ThurstoneLab  
**License:** GPL-3.0-or-later  
**Author:** Arquímedes De León Chacón Chacón

---

# Table of Contents

1. Introduction
2. Architectural Philosophy
3. High-Level Architecture
4. Directory Structure
5. Module Architecture
6. Data Flow
7. Analysis Lifecycle
8. Report Generation Architecture
9. Interpretation Engine
10. Graphical Architecture
11. Methodological Library
12. Internationalization
13. Documentation Architecture
14. Future Expansion
15. Design Principles

16. Forced-Choice Architecture

---

# 1. Introduction

ThurstoneLab has been designed as a modular scientific software platform for
declaring and checking forced-choice questionnaires, estimating them with
Thurstonian IRT models, comparing groups, planning questionnaires by simulation and
supporting methodological decision making.

The architecture prioritizes

• scientific rigor;

• modularity;

• maintainability;

• educational value;

• reproducibility.

Every component has a clearly defined responsibility.

-------------------------------------------------------------------------------

# Introducción

ThurstoneLab ha sido diseñado como una plataforma modular para declarar y revisar
cuestionarios de elección forzada, estimarlos con modelos IRT thurstonianos, comparar
grupos, planificar cuestionarios por simulación y apoyar la toma de decisiones
metodológicas.

La arquitectura prioriza

• rigor científico;

• modularidad;

• mantenibilidad;

• valor educativo;

• reproducibilidad.

Cada componente posee una responsabilidad claramente definida.

-------------------------------------------------------------------------------

# 2. Architectural Philosophy

The architecture follows five fundamental principles.

### Separation of responsibilities

Each file performs one well-defined task.

### Progressive workflow

Every analysis follows the same logical sequence.

### Educational software

The software explains statistical decisions rather than merely producing
results.

### Scientific transparency

Every methodological decision can be identified inside the source code.

### Scalability

New analyses should integrate without modifying the existing architecture.

-------------------------------------------------------------------------------

# Filosofía arquitectónica

Cada nuevo módulo debe adaptarse a la arquitectura existente.

La arquitectura nunca debe adaptarse a un módulo específico.

-------------------------------------------------------------------------------

# 3. High-Level Architecture

```
                USER

                  │

                  ▼

        User Interface (.yaml)

                  │

                  ▼

        Analysis Engine (.R)

                  │

                  ▼

    Statistical Computations

                  │

                  ▼

      Diagnostic Evaluation

                  │

                  ▼

 Methodological Interpretation

                  │

                  ▼

        Report Generation

                  │

                  ▼

            Final Output
```

-------------------------------------------------------------------------------

# Arquitectura general

Toda información sigue un flujo unidireccional.

No existen ciclos innecesarios.

-------------------------------------------------------------------------------

# 4. Directory Structure

```
ThurstoneLab/

│

├── R/

├── jamovi/

│   ├── i18n/

│   ├── icons/

│   └── js/

├── inst/

│   └── i18n/

├── data/

├── data-raw/

├── docs/

├── tests/

├── validation/

├── .github/

├── README.md

├── LICENSE

├── CODE_STYLE.md

├── DEVELOPER_GUIDE.md

├── ARCHITECTURE.md

├── CONTRIBUTING.md

├── NEWS.md

├── CITATION.cff

├── .zenodo.json

├── DESCRIPTION

└── NAMESPACE
```

-------------------------------------------------------------------------------

## Responsibilities

### R/

| File | Content |
| --- | --- |
| `tfc.b.R` | The analysis: tables, key findings, interpretation and report |
| `tfplan.b.R` | Simulation and sample size: planning a questionnaire without data |
| `design-helpers.R` | The block design as plain R: statements, status of each block, comparisons, linked groups, design as text and ThurMod code |
| `estimation-helpers.R` | Estimation as plain R: conditions that prevent it, syntax, starting values, corrected fit, problems of the solution and R code |
| `response-helpers.R` | Answers in every format, as comparisons |
| `partial-helpers.R` | Multiple imputation of unknown comparisons and corrected errors of linked blocks |
| `comparison-helpers.R` | Other models, mean utilities, classical scores, choices, residuals and desirability |
| `scores-helpers.R` | Scores, standard errors and reliability |
| `precision-helpers.R` | Expected error of the scores along each trait |
| `group-helpers.R` | Comparison between groups: invariance, DIF by block and differences in the traits |
| `simulation-helpers.R` | Regular designs, simulated samples, fast estimation without lavaan, sample size and comparison of designs |
| `mplus-helpers.R` | The model as Mplus text, never run |
| `interpretation-helpers.R` | Applied interpretation of each section and suggested decision |
| `plot-helpers.R` | All the plots |
| `help-texts.R` | Help: the fixed text of the report, apart so that it can move to the help panel of jamovi |
| `texts.R` | Text that depends on the data, read with `.tl_text(self, section, key)` |
| `shared-helpers.R` | Small helpers of the suite: Markdown texts, named placeholders, palettes, notices |
| `tfc.h.R`, `tfplan.h.R`, `00jmv.R` | Generated by the jamovi compiler; never edited by hand |

`design-helpers.R` does not use jamovi result objects, so every rule about
designs can be tested with small designs solved by hand and compared with
ThurMod.

### jamovi/

Defines analysis options and user interfaces. `js/tfc.events.js` fills the
drop-downs of each block with the declared statements, shows only the way of declaring the
design that is chosen, names a statement declared twice, and writes the blocks when
**Generate blocks in order** is pressed, after asking if they were edited by hand. `js/text-editor.js` is the editor with
line numbers that both analyses share. Also holds
`jamovi/icons/thurstonelab.svg`, the ribbon icon, which `jamovi/0000.yaml`
declares under `menuIcons:` for the `Thurstone Lab` menu group (the key must
match `menuGroup`).

### inst/

Package-installed resources: the translations in `inst/i18n/` and the
`CITATION` file, which builds `citation("ThurstoneLab")` from the package
metadata (`meta$Version`).

### data/ and data-raw/

`data/` ships the two simulated and the four real examples shown inside jamovi
(registered under `datasets:` in `jamovi/0000.yaml`); `data-raw/` holds the scripts that
simulate the first two and prepare the others.

### docs/

Contains project documentation. `docs/reviews/` keeps what was done about each review of the
module, what was not done and its limits.

### tests/

Tests with small designs solved by hand, and every stage of an unfinished
declaration.

### validation/

Comparison of the design, the estimation, the scores and the simulation with ThurMod and
lavaan, and with the parameters that generated the example. `results/` keeps the output behind
the figures of the documentation.

-------------------------------------------------------------------------------

# 5. Module Architecture

Every analysis consists of four primary components.

```
analysis.a.yaml

↓

analysis.u.yaml

↓

analysis.r.yaml

↓

analysis.b.R
```

-------------------------------------------------------------------------------

## analysis.a.yaml

Defines

• options

• variables

• controls

• defaults

-------------------------------------------------------------------------------

## analysis.u.yaml

Defines

• layout

• groups

• visibility

• interface organization

-------------------------------------------------------------------------------

## analysis.r.yaml

Defines

• result tables

• images

• texts, as Markdown (`Text`)

• code (`Preformatted`)

-------------------------------------------------------------------------------

## analysis.b.R

Implements

• validation

• computations

• diagnostics

• graphics

• interpretations

• reporting

-------------------------------------------------------------------------------

# 6. Data Flow

```
Traits, directions and blocks of two, three or four, from the boxes or the text

↓

Status of each block (correct, one trait only, empty, incomplete, repeated
statement, undeclared statement)

↓

Comparisons implied by the usable blocks (one, three or six per block)

↓

Linked groups and type of design

↓

Answers in their format as comparisons (valid, tied, incomplete, impossible or
circular). Every format checks its values against .tl_format_range() first

↓

Block map and comparison matrix

↓

Estimation, if asked: conditions that prevent it, starting values, lavaan (or
multiple imputation if comparisons are unknown), corrected fit and problems of the
solution

↓

Scores and their standard errors, only if the solution can be used

↓

Precision along the trait, from the same solution

↓

Comparison between groups, if there is a group variable: the same estimation in each
group, and the comparison of their parameters

↓

Interpretation Engine

↓

Report Assembly (methods paragraph and equivalent R code)

↓

Output
```

The simulation (`tfplan`) has no data. It goes from the design and the assumed values to
the reliability with known parameters, then to each sample size (simulate, estimate with
`.tl_quick_fit()`, compare with the assumed values), the comparison of designs and the
same interpretation and report. The design, the scores and the checks of the solution
are those of the main analysis.

-------------------------------------------------------------------------------

# Flujo de datos

Cada etapa depende únicamente de la anterior.

La simulación (`tfplan`) no tiene datos: parte del diseño y de los valores supuestos, y
usa el mismo diseño, las mismas puntuaciones y las mismas comprobaciones que el análisis
principal.

No deben existir cálculos redundantes: el diseño se calcula una sola
vez por ejecución y se reutiliza para tablas, gráficos e interpretación.

-------------------------------------------------------------------------------

# 7. Analysis Lifecycle

Every module should follow exactly the same lifecycle.

```
Initialization

↓

Validation

↓

Preparation

↓

Analysis

↓

Diagnostics

↓

Interpretation

↓

Recommendations

↓

Report

↓

Finish
```

This workflow must remain consistent throughout the project.

-------------------------------------------------------------------------------

# Ciclo de vida del análisis

La experiencia del usuario debe ser idéntica en todos los módulos.

-------------------------------------------------------------------------------

# 8. Report Generation Architecture

Reports are generated after every statistical computation has been completed.

The report is composed of

Introduction (only while nothing is declared)

↓

Key findings

↓

Design, blocks and balance of the statements

↓

Graphs

↓

Interpretation

↓

R code

↓

References

Each section should be generated independently.

Each result declares in its `.r.yaml` file the options that show it (`visible:
(estimate && showThresholds)`). The analysis only hides: in `.init()`, what the declared
design does not allow; in `.run()`, what could not be computed, with a notice that says
why. `visible: false` is left for what depends on the declaration or on the results. Code
goes in `Preformatted` results, apart from the text that explains it.

A report is only ever fully blocked (`jmvcore::reject()`) by a condition
that prevents the whole analysis from running. A single failed diagnostic
test never blocks the report — its row always renders, tiered "Not
computable" with a specific footnote. See CODE_STYLE.md §19.1.

-------------------------------------------------------------------------------

# Arquitectura del informe

La generación del informe nunca debe mezclarse con los cálculos estadísticos.

Cada resultado declara en su `.r.yaml` las opciones que lo muestran. El análisis solo
oculta: en `.init()`, lo que el diseño declarado no permite; en `.run()`, lo que no se
pudo calcular, con un aviso que dice por qué. `visible: false` queda para lo que depende
de la declaración o de los resultados. El código va en resultados `Preformatted`, aparte
del texto que lo explica.

Un informe solo queda completamente bloqueado (`jmvcore::reject()`) por
una condición que impide ejecutar todo el análisis. Una única prueba
diagnóstica fallida nunca bloquea el informe — su fila siempre se
renderiza, como "No computable" con una nota al pie específica. Ver
CODE_STYLE.md §19.1.

-------------------------------------------------------------------------------

# 9. Interpretation Engine

The interpretation engine represents one of the most important components of
ThurstoneLab.

Its objective is to transform statistical outputs into methodological
recommendations.

```
Statistical Results

↓

Methodological Rules

↓

Interpretation Templates

↓

Educational Explanation

↓

Recommendations
```

The engine should never merely reproduce numerical values.

-------------------------------------------------------------------------------

# Motor de interpretación

Toda interpretación debe responder

¿Qué ocurrió?

¿Por qué?

¿Qué significa?

¿Qué debe hacer ahora el investigador?

-------------------------------------------------------------------------------

# 10. Graphical Architecture

Graphs are organized according to methodological purpose.

```
Design: block map (which statements are ranked together, and which blocks they link)
and comparison matrix (which statements, and which traits, are compared)

↓

Answers: proportions of the choices and declared desirability

↓

Model: loadings, trait correlations, mean utilities and residuals

↓

Scores: distribution, precision along the trait, reliability, profile of a person and
classical scores

↓

Groups: differences in the traits and blocks that work differently

↓

Planning (tfplan): reachable reliability, sample size and comparison of designs
```

Graphs should reinforce interpretation rather than duplicate numerical
results.

The comparison matrix inherits its visual identity from jamovi's own
Theme/Palette settings via its native `ggtheme`/`theme` mechanism. The block
map is the one exception: it is a diagram without axes, and jamovi's `ggtheme`
would draw axes and a panel background behind it. Its trait colors still follow
jamovi: `.tl_plot_series_palette()` asks `jmvcore::colorPalette()` for the
palette chosen in jamovi's settings. Direction is shown by the shape of the
node, not only by color. The render functions receive plain data through
`image$state`.

-------------------------------------------------------------------------------

# Arquitectura gráfica

Los gráficos constituyen herramientas metodológicas.

No elementos decorativos.

La matriz de comparaciones hereda su identidad visual de los ajustes de
Tema/Paleta de jamovi vía su mecanismo nativo `ggtheme`/`theme`. El mapa de
bloques es la excepción: es un diagrama sin ejes, y el `ggtheme` de jamovi
dibujaría ejes y un fondo de panel detrás. Los colores de los rasgos siguen a
jamovi: `.tl_plot_series_palette()` pide a `jmvcore::colorPalette()` la paleta
elegida en los ajustes. La dirección se muestra con la forma del nodo, no solo
con el color. Las funciones de render reciben datos simples vía `image$state`.

-------------------------------------------------------------------------------

# 11. Methodological Library

There is no library analysis in the menu. The explanations live in the
analysis itself: the introduction, the help of each section and plot
(fixed text, `help-texts.R`), the applied interpretations and the suggested decision
(text that depends on the data).

Per-analysis citations use jamovi's native mechanism (`jamovi/00refs.yaml` +
`refs:` on each `Table`). The complete APA 7th edition reference list lives in
`docs/Bibliography.md`. There is no Bibliography analysis in the menu.

-------------------------------------------------------------------------------

# Biblioteca metodológica

No hay un análisis de biblioteca en el menú. Las explicaciones
están en el propio análisis: la introducción, las ayudas de cada sección y de
cada gráfico (texto fijo, `help-texts.R`), las interpretaciones aplicadas y la decisión
sugerida (texto que depende de los datos).

Las citas por análisis usan el mecanismo nativo de jamovi
(`jamovi/00refs.yaml` + `refs:` en cada `Table`). La lista completa en APA 7.ª
edición vive en `docs/Bibliography.md`. No hay un análisis Bibliography en el
menú.

-------------------------------------------------------------------------------

# 12. Internationalization

ThurstoneLab is bilingual through two separate mechanisms.

```
Source code comments          Everything the user reads
                              (jamovi i18n)

English, then a Spanish       Follows jamovi's own language setting:
"# ES:" block below           menus, result titles and the report text
(CODE_STYLE.md)               alike. One catalog, jamovi/i18n/catalog.pot
                              + es.po, compiled to inst/i18n/es.json.
```

The catalog is jamovi's native mechanism. Its compiler extracts every
title, description and label from the .a.yaml, .u.yaml, .r.yaml and
0000.yaml files, and every literal string inside jmvcore's `.()` in `R/`.
Report text assembled at runtime lives in `R/texts.R`, in English, as
`.("...")` literals keyed by (section, key) and read with
`.tl_text(self, section, key)`; short labels are written as `.("...")`
where they are used. Variable parts are filled after translation, so each
sentence stays one translatable unit: named placeholders (`{persons}`) with
`.tl_fill()` when there is more than one value, `sprintf()` for a single one.

Rules that follow from how `.()` works:

• `.()` finds the analysis (`self`) in its calling frame, so a helper
outside the analysis class takes `self` as its first argument (as jmv's
own `errors.R` does), or receives text already translated.

• Each string passed to `.()` is a literal, so the catalog tooling can
extract it; a computed key is resolved inside `.tl_text()`, never by
building the English text at runtime.

• Every source string is written in English. gettext maps one source string
to one translation, so the same English string cannot take two different
Spanish translations; reword one of them instead.

• Outside jamovi (tests, a plain R session), `.()` follows LANGUAGE, then
LC_MESSAGES, then English; the tests use `LANGUAGE=es` to check the Spanish
report.

A new language is one more `.po` file, with no R code changes. There is no
module-level language option: the report follows the language chosen in jamovi.
`en.po` has no translations on purpose (CODE_STYLE.md §20).

-------------------------------------------------------------------------------

# Internacionalización

ThurstoneLab es bilingüe mediante dos mecanismos separados.

```
Comentarios de código         Todo lo que lee el usuario
                              (i18n de jamovi)

Inglés, seguido de un         Sigue el ajuste de idioma de jamovi: menús,
bloque "# ES:" en español     títulos de resultados y texto del informe
debajo (CODE_STYLE.md)        por igual. Un solo catálogo,
                              jamovi/i18n/catalog.pot + es.po, compilado
                              en inst/i18n/es.json.
```

El catálogo es el mecanismo nativo de jamovi. Su compilador extrae cada
title, description y label de los archivos .a.yaml, .u.yaml, .r.yaml y
0000.yaml, y cada texto literal dentro de `.()` de jmvcore en `R/`. El
texto del informe que se arma en tiempo de ejecución vive en `R/texts.R`,
en inglés, como literales `.("...")` indexados por (sección, clave) y
leídos con `.tl_text(self, sección, clave)`; las etiquetas cortas se
escriben como `.("...")` donde se usan. Las partes variables se llenan
después de traducir, para que cada oración siga siendo una sola unidad
traducible: marcadores con nombre (`{persons}`) con `.tl_fill()` si hay más de
un valor, y `sprintf()` si hay uno solo.

Reglas que se derivan de cómo funciona `.()`:

• `.()` busca el análisis (`self`) en el marco que lo llama, así que una
función auxiliar fuera de la clase del análisis recibe `self` como primer
argumento (igual que `errors.R` de jmv), o recibe el texto ya traducido.

• Cada texto pasado a `.()` es un literal, para que las herramientas del
catálogo puedan extraerlo; una clave calculada se resuelve dentro de
`.tl_text()`, nunca armando el texto en inglés en tiempo de ejecución.

• Todo texto fuente se escribe en inglés. gettext asigna una traducción a
cada texto fuente, así que un mismo texto en inglés no puede tener dos
traducciones distintas al español; en ese caso se reformula uno de ellos.

• Fuera de jamovi (pruebas, una sesión simple de R), `.()` sigue LANGUAGE,
luego LC_MESSAGES y luego el inglés; las pruebas usan `LANGUAGE=es` para
comprobar el informe en español.

Un idioma nuevo es un archivo `.po` más, sin cambios en el código R. No hay
una opción de idioma propia del módulo: el informe sigue el idioma elegido en
jamovi. `en.po` va sin traducciones a propósito (CODE_STYLE.md §20).

-------------------------------------------------------------------------------

# 13. Documentation Architecture

Documentation exists at four levels.

```
Repository

↓

Module

↓

Source File

↓

Function
```

Each level should answer progressively more detailed questions.

Repository

What is ThurstoneLab?

Module

What analysis is implemented?

Source File

How is the analysis organized?

Function

How is each task performed?

-------------------------------------------------------------------------------

# Arquitectura documental

La documentación constituye un componente de la arquitectura.

No un elemento accesorio.

-------------------------------------------------------------------------------

# 14. Future Expansion

Phases 1 to 6 exist:

| Phase | Content | Functions |
| --- | --- | --- |
| 1 (0.1.0) | Declaration and preview of the block design | own code, checked against `metablock()`, `count.xblocks()` and `i.name()` of ThurMod |
| 2 (0.2.0) | Estimation of the Thurstonian model, with fit corrected for the redundancy of the comparisons | ThurMod and lavaan |
| 3 (0.2.0) | Scores and their precision, saved to the data | own code, checked against a corrected `get.scores()` of ThurMod |
| 4 (1.0.0) | Every answer format, linked blocks, blocks of two and four, and comparison of models | own code for the unknown comparisons, checked in `validation/` |
| 5 (1.0.0) | Precision along the trait and comparison between groups (invariance, DIF and differences in the traits) | own code, checked against a joint model in lavaan and in simulated data |
| 6 (1.1.0) | Simulation of designs, sample size and comparison of block sizes; Mplus syntax as text | own code, checked against lavaan; ThurMod for the Mplus syntax |
| 7 (1.2.0) | Checked ranks, errors of the imputation that count its autocorrelation, limits of size and a calculation that can be stopped | own code, checked in `tests/` and `validation/` |

-------------------------------------------------------------------------------

# Expansión futura

Existen las fases 1 a 6: declarar y revisar el diseño de bloques, estimar el
modelo, dar puntuaciones con su precisión, leer todos los formatos y tamaños de
bloque, comparar grupos y simular diseños.

-------------------------------------------------------------------------------

# 15. Design Principles

Every architectural decision should satisfy the following principles.

### Scientific

Algorithms should faithfully implement accepted statistical procedures.

### Educational

Users should understand every methodological decision.

### Modular

Components should remain independent whenever possible.

### Transparent

Every important decision should be documented.

### Maintainable

Future developers should understand the architecture without external guidance.

### Consistent

Every module should behave as part of the same software ecosystem.

### Reproducible

Analyses should produce reproducible results from identical data.

-------------------------------------------------------------------------------

# Principios de diseño

La arquitectura de ThurstoneLab pretende equilibrar

ingeniería del software,

metodología estadística,

experiencia del usuario

y

valor educativo.

Estos principios deberán preservarse durante toda la evolución del proyecto.

-------------------------------------------------------------------------------

# 16. Forced-Choice Architecture

Ten conditions of forced-choice data shape the module.

**The design is not in the data.** Which statements were ranked together, what
trait each one measures and its direction cannot be read from the columns. A
wrong block still gives numbers, so the design is declared and shown before
anything is estimated.

**Ties reveal a wrong block.** Ranks given within a block never tie. The table
of blocks counts strict orders, ties and incomplete rows, and the key findings
name the blocks with ties.

**One column per statement is not enough for every design.** The boxes read the
rank of each statement within its block. Other formats and statements repeated in
several blocks are declared as text, and the columns are read block after block.
If their number does not fit, nothing is read.

**A partial answer is not a missing one.** Who marks only the best statement does not
tell the order of the others, and what is unknown depends on the answer. Leaving it
out would bias the estimation, so `.tl_fit_partial()` completes it from the model.

The completions form one chain and resemble each other, so Rubin's rules use the number
of independent completions that the chain is worth, measured from its autocorrelation
(`.tl_chain_distance()`), and never its length. The parameters are kept within limits
in each step, and the report says how often they were reached.

**A size has a limit.** In large designs the time of the estimation grows with
about the fourth to sixth power of the comparisons, and its memory with the fourth. `.tl_limits` holds the largest
sizes. Above one, the analysis gives a notice and everything that does not need the step
that was left out; it never starts a wait without end.

**A run can be stopped.** jamovi stops an analysis with an error raised by
`private$.checkpoint()`. So a checkpoint goes in every step of a loop that can be long and
always **outside** a `tryCatch()`, which would take the stop for a failed step. Inside loops it
is called with `FALSE`, which does not send the results. The estimation of lavaan is one call
and cannot be stopped halfway: the limits keep it bounded.

**An unfinished design is normal.** The user declares it step by step, so
there is no Category A error here (CODE_STYLE.md §19.1): a wrong block keeps its
row, says what to correct and is left out of the preview. The model waits until
every block is right.

**A good fit does not make a solution usable.** With few traits and only positive
statements, a model can converge and fit well with impossible trait
correlations. `.tl_solution_problems()` looks for those signs, and any of them
withholds the scores. A solution whose errors are so large that no loading of a trait
differs from zero is one of them.

**A rank has a range.** Ratings or a wrong column also have an order, and the model would
fit it. So a rank must be a whole number from 1 to the size of the block; the rest is
impossible, is counted by column and gives no comparison. The module and the R code of the
report take the range from the same function, `.tl_format_range()`. It is not a detector of
ratings: a row with 1, 2 and 3 in some order cannot be told from a valid order.

**The coding of the ranks cannot be checked.** If the highest number is the first
choice and the module reads the lowest, the fit is the same and every score is
reversed. So the coding is an option, and a note under the scores names it.

**A difference between groups belongs to a block.** Only differences between
statements are observed, and each group has its own scale. So every group is estimated
separately, its parameters are put on units that do not depend on the statement that
fixes the scale, and whole blocks are tested. The remaining blocks are the anchors, and
if half or more are flagged there is no safe anchor and the module says so. The search in
each group starts from the solution of all the persons and keeps the unique variances that
it kept at 0.05; the methods paragraph says so. Holm's adjustment covers all the blocks in
all the pairs of groups. A group gets no rescue that the main analysis would not get, and
every variance kept above zero is named.

**The estimation is stored, not the lavaan object.** The state of the fit table
keeps plain tables and scores, so changing what is shown does not estimate again.

-------------------------------------------------------------------------------

# Arquitectura para elección forzada

Diez condiciones de los datos de elección forzada dan forma al módulo.

**El diseño no está en los datos.** Qué afirmaciones se ordenaron juntas, qué
rasgo mide cada una y su dirección no se pueden leer de las columnas. Un bloque
equivocado también da números, así que el diseño se declara y se muestra antes
de estimar nada.

**Los empates delatan un bloque equivocado.** Los rangos dados dentro de un
bloque nunca empatan. La tabla de bloques cuenta órdenes estrictos, empates y
filas incompletas, y los hallazgos clave nombran los bloques con empates.

**Una columna por afirmación no basta para todo diseño.** Las cajas leen el rango de
cada afirmación dentro de su bloque. Los demás formatos y las afirmaciones repetidas
en varios bloques se declaran como texto, y las columnas se leen bloque tras bloque.
Si su número no encaja, no se lee nada.

**Una respuesta parcial no es una respuesta ausente.** Quien marca solo la mejor
afirmación no dice el orden de las demás, y lo que falta depende de la respuesta.
Dejarlo fuera sesgaría la estimación, así que `.tl_fit_partial()` lo completa con el
modelo. Las compleciones forman una cadena y se parecen entre sí, así que las reglas de
Rubin usan el número de compleciones independientes a las que equivale la cadena, medido
con su autocorrelación (`.tl_chain_distance()`), y nunca su longitud. Los parámetros se
mantienen dentro de unos límites en cada paso, y el informe dice cada cuánto se alcanzaron.

**Un diseño sin terminar es normal.** El usuario lo declara paso a paso, así que
aquí no hay errores de Categoría A (CODE_STYLE.md §19.1): un bloque equivocado
conserva su fila, dice qué corregir y queda fuera de la vista previa. El modelo
espera a que todos los bloques estén bien.

**Un buen ajuste no hace utilizable una solución.** Con pocos rasgos y solo
afirmaciones positivas, un modelo puede converger y ajustar bien con
correlaciones imposibles entre rasgos. `.tl_solution_problems()` busca esas
señales, y cualquiera de ellas retiene las puntuaciones. Una de ellas es que ninguna
carga de un rasgo se distinga de cero.

**Un rango tiene límites.** Las puntuaciones de una escala o una columna equivocada también
tienen un orden, y el modelo lo ajustaría. Por eso un rango debe ser un número entero de 1 al
tamaño del bloque; lo demás es imposible, se cuenta por columna y no da comparaciones. El
módulo y el código R del informe toman los límites de la misma función,
`.tl_format_range()`. No detecta puntuaciones de escala: una fila con 1, 2 y 3 en algún orden
no se distingue de un orden válido.

**La codificación de los rangos no se puede comprobar.** Si el número más alto es
la primera elección y el módulo lee el más bajo, el ajuste es el mismo y todas las
puntuaciones salen invertidas. Por eso la codificación es una opción, y una nota
bajo las puntuaciones la nombra.

**Una diferencia entre grupos pertenece a un bloque.** Solo se observan diferencias entre
afirmaciones, y cada grupo tiene su propia escala. Por eso cada grupo se estima por
separado, sus parámetros se llevan a unidades que no dependen de la afirmación que fija la
escala, y se prueban bloques enteros. Los demás bloques son las anclas; si se señala la
mitad o más, no hay un ancla segura y el módulo lo dice. La búsqueda en cada grupo parte
de la solución de todas las personas y mantiene las varianzas únicas que ella mantuvo en
0,05; el párrafo de métodos lo dice. El ajuste de Holm abarca todos los bloques en todas
las parejas de grupos. Un grupo no recibe ningún rescate que el análisis principal no
recibiría, y toda varianza mantenida por encima de cero se nombra.

**Se guarda la estimación, no el objeto de lavaan.** El estado de la tabla de
ajuste conserva tablas simples y puntuaciones, para que cambiar lo que se muestra
no estime de nuevo.

-------------------------------------------------------------------------------

# Final Statement

ThurstoneLab is designed to make forced-choice measurement teachable: every
decision about the design can be traced to its source literature and explained
in plain language.

-------------------------------------------------------------------------------

# Declaración final

ThurstoneLab está diseñado para que la medición con elección forzada pueda
enseñarse: cada decisión sobre el diseño puede rastrearse hasta su literatura de
origen y explicarse en lenguaje claro.

-------------------------------------------------------------------------------

**End of document**
