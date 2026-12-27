# ThurstoneLab Developer Guide

**Version:** 1.1 (2026-12-27: brought up to ThurstoneLab 1.2.0. Adopted from EGAnetLab's
DEVELOPER_GUIDE.md on 2026-12-25; sections 3, 6, 8, 10, 12, 17 and 18 adapted to
forced-choice designs)  
**Project:** ThurstoneLab  
**License:** GPL-3.0-or-later  
**Author:** Arquímedes De León Chacón Chacón

---

# Table of Contents

1. Introduction
2. Project Philosophy
3. Project Structure
4. Understanding a Jamovi Module
5. Development Workflow
6. Creating a New Analysis
7. User Interface Standards
8. Statistical Workflow
9. Report Generation
10. Graphical Standards
11. Methodological Interpretations
12. Documentation Standards
13. Coding Standards
14. Testing
15. Version Control
16. Scientific Integrity
17. Release Checklist
18. Future Development

---

# 1. Introduction

Welcome to the ThurstoneLab development team.

This guide explains how every new analysis should be designed, implemented,
documented and maintained.

The objective is to ensure that every module developed for ThurstoneLab
maintains the same scientific quality, user experience and editorial style.

This document complements **CODE_STYLE.md**.

---

# Introducción

Bienvenido al equipo de desarrollo de ThurstoneLab.

Esta guía explica cómo debe diseñarse, implementarse, documentarse y mantenerse
cada nuevo análisis.

Su objetivo es garantizar que todos los módulos mantengan la misma calidad
científica, experiencia de usuario y estilo editorial.

Este documento complementa a **CODE_STYLE.md**.

-------------------------------------------------------------------------------

# 2. Project Philosophy

ThurstoneLab is not simply a statistical software package.

It is an educational platform designed to improve statistical decision making.

Every module must therefore:

• teach;

• justify;

• explain;

• recommend;

• document.

Every programming decision should reflect these principles.

-------------------------------------------------------------------------------

# Filosofía del proyecto

ThurstoneLab no es simplemente un programa estadístico.

Es una plataforma educativa diseñada para mejorar la toma de decisiones
metodológicas.

Cada módulo debe:

• enseñar;

• justificar;

• explicar;

• recomendar;

• documentar.

Toda decisión de programación debe reflejar estos principios.

-------------------------------------------------------------------------------

# 3. Project Structure

The project follows the standard Jamovi architecture.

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

│

├── README.md

├── LICENSE

├── CODE_STYLE.md

├── DEVELOPER_GUIDE.md

├── ARCHITECTURE.md

├── CONTRIBUTING.md

├── NEWS.md

├── CITATION.cff

├── .zenodo.json

├── NAMESPACE

└── DESCRIPTION
```

-------------------------------------------------------------------------------

# Estructura del proyecto

Cada directorio tiene una responsabilidad específica.

**R/**

Statistical algorithms.

**jamovi/**

User interface definitions, plus the ribbon icon `jamovi/icons/thurstonelab.svg`,
declared in `jamovi/0000.yaml` under `menuIcons:` with the key `Thurstone Lab`
(it must match `menuGroup` in `tfc.a.yaml`). jamovi does not read an
`icon:` key, so do not add one. The rules of jamovi for the icon and how to
redraw it are in `docs/logo/README.md`. The bundled example datasets live in `data/`.

**inst/**

Package-installed translations (`inst/i18n/`) and the `CITATION` file.
`citation("ThurstoneLab")` takes the version from `meta$Version`, so it does
not need editing when the version changes.

**data/ and data-raw/**

`data/` ships the example datasets shown inside jamovi, two simulated and four
real ones; `data-raw/` holds the scripts that rebuild them.

**docs/**

Project documentation.

**tests/**

Tests with small designs solved by hand, answers in every format and the texts of the
report.

**validation/**

Scripts that compare the design, the estimation, the formats, the scores, the groups and the
simulation with ThurMod and lavaan, with simulated parameters and with the figures that the
documents give. A figure of the documentation about how the module performs must come from one
of them, with its output in `validation/results/` (`validation/record.R`).

-------------------------------------------------------------------------------

# 4. Understanding a Jamovi Module

Every statistical analysis consists of four main files.

```
analysis.a.yaml

analysis.u.yaml

analysis.r.yaml

analysis.b.R
```

-------------------------------------------------------------------------------

## analysis.a.yaml

Defines the analysis options available to the user.

Responsibilities

• Variables

• Factors

• Covariates

• Checkboxes

• Radio buttons

• Option defaults

-------------------------------------------------------------------------------

## analysis.u.yaml

Defines the visual interface.

Responsibilities

• Layout

• Groups

• Controls

• Icons

• User experience

-------------------------------------------------------------------------------

## analysis.r.yaml

Defines the result objects.

Responsibilities

• Tables

• Images

• Text (Markdown)

• Preformatted (code)

• References

-------------------------------------------------------------------------------

## analysis.b.R

Implements the statistical engine.

Responsibilities

• Validation

• Data preparation

• Statistical analysis

• Diagnostics

• Graphics

• Interpretations

• Report generation

-------------------------------------------------------------------------------

# 5. Development Workflow

Every new module should follow the same workflow.

```
Research

↓

Design

↓

Interface

↓

Implementation

↓

Interpretation

↓

Graphics

↓

Documentation

↓

Testing

↓

Review

↓

Release
```

Never implement a module without first defining its methodological objective.

-------------------------------------------------------------------------------

# Flujo de desarrollo

Todo módulo debe seguir exactamente este proceso.

Nunca comenzar programando.

Siempre comenzar diseñando el análisis.

-------------------------------------------------------------------------------

# 6. Creating a New Analysis

Recommended sequence.

Step 1

Define the methodological objective.

Step 2

Define the ThurMod and lavaan functions and the methodological decisions
involved.

Step 3

Identify required diagnostics.

Step 4

Design the interface.

Step 5

Implement calculations.

Step 6

Develop graphical diagnostics.

Step 7

Write methodological interpretations.

Step 8

Generate report.

Step 9

Document code.

Step 10

Validate results.

-------------------------------------------------------------------------------

# 7. User Interface Standards

The interface should always be intuitive.

Recommended order.

```
Variables

↓

Grouping variables

↓

Statistical options

↓

Diagnostics

↓

Graphs

↓

Report options
```

Avoid crowded interfaces.

Group related options.

Use consistent terminology.

-------------------------------------------------------------------------------

# Estándares de interfaz

La interfaz debe ser consistente entre todos los módulos.

El usuario nunca debe aprender una nueva organización al cambiar de análisis.

-------------------------------------------------------------------------------

# 8. Statistical Workflow

Every analysis should follow the same internal sequence.

```
Read the declaration (.tl_design: statements, blocks, status of each block)

↓

Lay out the tables (.init: everything that does not need the data)

↓

Answers as comparisons, in any format (.tl_answers: valid, tied, incomplete, impossible
or circular rows)

↓

Estimation, if asked (.tl_estimation_problem first; then lavaan, or .tl_fit_partial with
unknown comparisons; .tl_solution_problems decides if it can be used)

↓

Scores, precision along the trait and comparison between groups

↓

Graphics (state = plain data frames only)

↓

Interpretation (interpretation-helpers.R, texts.R) and help (help-texts.R)

↓

Report (methods paragraph and equivalent R code for ThurMod and lavaan)
```

`tfplan` has no data: it simulates the answers and follows the same sequence from the
estimation on (ARCHITECTURE.md §6).

-------------------------------------------------------------------------------

# Flujo estadístico

Este flujo constituye la arquitectura lógica oficial de ThurstoneLab.

No debe alterarse sin una justificación metodológica.

-------------------------------------------------------------------------------

# 9. Report Generation

Reports should be educational.

Every report should answer four questions.

What happened?

Why?

How should it be interpreted?

What should the researcher do next?

Never report numbers without interpretation.

A blocking condition (missing variable, wrong factor-level count, a model
that fails to fit entirely) is not the same failure as one diagnostic test
failing while the rest of the analysis succeeds. See CODE_STYLE.md §19.1
for the Category A/Category B distinction — the first calls
`jmvcore::reject()`, the second always renders its row as "Not computable"
with a specific footnote. Never silently drop a row.

-------------------------------------------------------------------------------

# Generación del informe

El informe constituye el principal producto del análisis.

Debe ser útil tanto para estudiantes como para investigadores.

Una condición bloqueante no es la misma falla que una prueba diagnóstica
individual que falla mientras el resto del análisis se completa. Ver
CODE_STYLE.md §19.1 para la distinción entre Categoría A y Categoría B —
la primera llama a `jmvcore::reject()`, la segunda siempre renderiza su
fila como "No computable" con una nota al pie específica. Nunca descartar
una fila en silencio.

-------------------------------------------------------------------------------

# 10. Graphical Standards

Graphics are methodological tools.

They are not decorative elements.

Order: design, answers, model, scores and groups (ARCHITECTURE.md §10). Each plot has its
help below, and a test requires it.

All graphics should maintain a consistent visual identity.

Visual identity comes from jamovi itself, not from a module-level
reimplementation. Every render function signature is
`function(image, ggtheme, theme, ...)`; build the plot on `+ ggtheme` so it
follows the user's own jamovi Theme/Palette settings. Derive fixed colors
(point, line, alert, ref) from `theme$color`/`theme$fill` via a small
`.plotColors(theme)` helper — see AssumptionsLab's `logcheck.b.R` for the
reference pattern. The block map is the documented exception
(ARCHITECTURE.md §10): it is a diagram without axes and does not add `ggtheme`.
Never add a module-level palette or style option: it duplicates jamovi's own
settings. For N-category colors use `.tl_plot_series_palette(n, theme)`,
which returns `jmvcore::colorPalette()` for the palette chosen in jamovi. When a manual N-category
scale is needed, apply it via `scale_color_manual()`/`scale_fill_manual()`
placed *after* `+ ggtheme` in the chain — ggtheme's own discrete scale
otherwise silently wins.

-------------------------------------------------------------------------------

# Estándares gráficos

Los gráficos deben apoyar la interpretación metodológica.

Nunca deben incluirse únicamente por motivos estéticos.

La identidad visual proviene del propio jamovi, no de una reimplementación
a nivel de módulo. Toda función de render tiene la firma
`function(image, ggtheme, theme, ...)`; construir el gráfico sobre
`+ ggtheme` para que siga los ajustes de Tema/Paleta que el usuario ya
tiene configurados en jamovi. Derivar los colores fijos (punto, línea,
alerta, referencia) desde `theme$color`/`theme$fill` mediante un pequeño
ayudante `.plotColors(theme)` — ver `logcheck.b.R` de AssumptionsLab como patrón de
referencia. Nunca agregar una opción de paleta o de estilo a nivel de
módulo: duplica los ajustes de jamovi. Para colores de N categorías usar
`.tl_plot_series_palette(n, theme)`, que devuelve `jmvcore::colorPalette()`
con la paleta elegida en jamovi. Cuando se necesite una escala manual de N categorías, aplicarla
vía `scale_color_manual()`/`scale_fill_manual()` colocada *después* de
`+ ggtheme` en la cadena — de lo contrario, la escala discreta propia de
ggtheme gana en silencio.

-------------------------------------------------------------------------------

# 11. Methodological Interpretations

Every statistical result should include an interpretation.

Interpretations should explain

what,

why,

importance,

limitations,

recommendations.

Never interpret only p-values.

Always explain methodological implications.

-------------------------------------------------------------------------------

# Interpretaciones metodológicas

ThurstoneLab is an educational project.

Interpretations therefore have higher priority than numerical results.

-------------------------------------------------------------------------------

# 12. Documentation Standards

All source files must comply with CODE_STYLE.md.

Documentation must explain

purpose,

design,

methodology,

architecture,

limitations.

Comments should answer questions that code alone cannot answer.

-------------------------------------------------------------------------------

# Estándares de documentación

Toda documentación debe mantenerse bilingüe.

English

↓

Spanish

ThurstoneLab has two separate bilingual mechanisms — do not confuse them.

1. **Source comments.** Every `.R`/`.yaml` comment: English, then a
   Spanish `# ES:` block immediately below. Governed by CODE_STYLE.md.
2. **jamovi's catalog.** Everything the user reads: option-panel titles,
   result and column titles, and the report text assembled in R. The yaml
   strings are extracted by jamovi's compiler; report text is written in
   English inside `.()` (in `R/texts.R`, read with `.tl_text(self, section,
   key)`, or inline for short labels). Spanish lives in
   `jamovi/i18n/es.po`, compiled to `inst/i18n/es.json`. Everything follows
   jamovi's own language setting. See ARCHITECTURE.md §12.

To add or change a report string: edit the English `.()` literal, then add
or update its entry in `jamovi/i18n/catalog.pot` and `es.po` (with
`jmvtools::i18nUpdate("es")` where available) and rebuild the module so
`inst/i18n/es.json` is regenerated. `jamovi/i18n/en.po` has no translations and
must stay (CODE_STYLE.md §20). Run the tests with `LANGUAGE=es` to see
the Spanish report.

-------------------------------------------------------------------------------

# ES:

ThurstoneLab tiene dos mecanismos bilingües separados — no confundirlos.

1. **Comentarios de código fuente.** Cada comentario `.R`/`.yaml`: inglés,
   seguido de un bloque `# ES:` en español inmediatamente debajo. Regido
   por CODE_STYLE.md.
2. **Catálogo de jamovi.** Todo lo que lee el usuario: títulos del panel de
   opciones, títulos de resultados y columnas, y el texto del informe que
   se arma en R. El compilador de jamovi extrae los textos del yaml; el
   texto del informe se escribe en inglés dentro de `.()` (en `R/texts.R`,
   leído con `.tl_text(self, sección, clave)`, o en línea para etiquetas
   cortas). El español vive en `jamovi/i18n/es.po`, compilado en
   `inst/i18n/es.json`. Todo sigue el ajuste de idioma de jamovi. Ver
   ARCHITECTURE.md §12.

Para agregar o cambiar un texto del informe: edite el literal en inglés de
`.()`, luego agregue o actualice su entrada en `jamovi/i18n/catalog.pot` y
`es.po` (con `jmvtools::i18nUpdate("es")` cuando esté disponible) y
reconstruya el módulo para que se regenere `inst/i18n/es.json`. `jamovi/i18n/en.po` no lleva
traducciones y debe permanecer (CODE_STYLE.md §20). Ejecute
las pruebas con `LANGUAGE=es` para ver el informe en español.

-------------------------------------------------------------------------------

# 13. Coding Standards

Code must be

Readable.

Modular.

Consistent.

Maintainable.

Avoid duplicated code.

Avoid unnecessary complexity.

Prefer explicit names.

Document methodological decisions.

A small helper (formula-quoting, a `Table$addRow()` wrapper, a
Markdown builder) declared identically as a local closure in two or more
`.b.R` files belongs in `shared-helpers.R` instead, as a top-level `.tl_*()`
function. This is not only style: a formula-quoting bug that crashed on
variable names with spaces went unnoticed for months because one file's
local copy of the fix was simply never written — a duplicated helper is a
duplicated place to forget the fix. Alias it locally
(`qname <- .tl_qname`) rather than rewriting every call site, so the
shared logic still reads with a short name.

-------------------------------------------------------------------------------

# Estándares de programación

El objetivo no es escribir menos código.

El objetivo es escribir mejor código.

Un ayudante pequeño (entrecomillado de fórmulas, un envoltorio de
`Table$addRow()`, un constructor de Markdown) declarado idéntico como
closure local en dos o más archivos `.b.R` pertenece en `shared-helpers.R`
en su lugar, como función `.tl_*()` de nivel superior. Esto no es solo
estilo: un bug de entrecomillado de fórmulas que se caía con nombres de
variable con espacio pasó desapercibido por meses porque a un archivo
simplemente le faltaba la copia local del arreglo — un ayudante duplicado
es un lugar duplicado donde olvidar el arreglo. Crear un alias local
(`qname <- .tl_qname`) en vez de reescribir cada punto de llamada, para
que la lógica compartida se siga leyendo con un nombre corto.

-------------------------------------------------------------------------------

# 14. Testing

Before releasing any module verify

□ Compiles correctly.

□ No warnings.

□ No runtime errors.

□ Numerical validation completed.

□ Graphics generated correctly.

□ Interpretations consistent.

□ Documentation updated.

□ Translation verified.

□ User interface reviewed.

□ Every loop that can be long has a checkpoint outside any `tryCatch()`, and what grows with
  the data has a limit in `.tl_limits`.

□ Plots render correctly under jamovi's default theme and at least one
  non-default palette (colorblind-safe or viridis).

□ If any `.a.yaml`/`.u.yaml`/`.r.yaml` text changed, `jmvtools::i18nUpdate("es")`
  was run and every new string has a translation.

-------------------------------------------------------------------------------

# Pruebas

Ningún módulo debe considerarse terminado sin completar esta lista.

-------------------------------------------------------------------------------

# 15. Version Control

Every significant modification should include

Description

Reason

Files modified

Potential impact

Future considerations

Maintain a clear project history.

-------------------------------------------------------------------------------

# Control de versiones

Todo cambio debe poder justificarse.

-------------------------------------------------------------------------------

# 16. Scientific Integrity

Never

modify calculations to obtain expected results.

Never

hide methodological limitations.

Never

remove observations without justification.

Always

prioritize methodological transparency.

Scientific integrity has priority over software convenience.

-------------------------------------------------------------------------------

# Integridad científica

La credibilidad del proyecto depende de la transparencia de sus decisiones.

-------------------------------------------------------------------------------

# 17. Release Checklist

Before publishing a new version verify

□ GPL header.

□ Documentation updated.

□ CODE_STYLE compliance.

□ Bilingual comments.

□ NEWS updated, with the date of the version.

□ Minimum versions of ThurMod and lavaan in `DESCRIPTION`, and `minApp` in
  `jamovi/0000.yaml`, equal to those tested, and the same in the README.

□ One licence everywhere: GPL-3.0-or-later.

□ README updated.

□ Version updated in `DESCRIPTION`, `jamovi/0000.yaml`, `CITATION.cff`,
  `.zenodo.json` and the yaml files.

□ Tests completed.

□ Examples verified.

□ Repository synchronized.

□ `jamovi/i18n/catalog.pot`/`es.po` regenerated if any interface text
  changed (`jmvtools::i18nUpdate("es")`).

□ `R/*.h.R` and `R/00jmv.R` regenerated with `jmvtools::prepare()` after any
  `.yaml` change.

□ Agreement with ThurMod confirmed
  (`validation/`), and the figures of the documents equal to those of `validation/results/`.

□ `build-jmo.yml` passes on `main`: it compiles the `.jmo` for Windows, macOS (arm64 and x64)
  and Linux and runs the tests with the R and the packages of jamovi. These platforms and those
  of the workflow must be the same.

□ `.jmo` installed and opened in the window of jamovi on at least one of those systems, and the
  release notes say on which.

□ The version of jamovi is the same in `build-jmo.yml` (`JAMOVI_VERSION`, `R_VERSION` and the
  image of Linux), `jamovi-check.yml` (`R_VERSION`) and `minApp` in `jamovi/0000.yaml`.

□ Every option that feeds the state of a table or plot is in its `clearWith`.

□ Every result declares in its `.r.yaml` the options that show it, and what cannot be
  computed has a notice that says why.

□ The methods paragraph and the R code say only what was run.

□ No SVG carries metadata of a third party
  (`git grep -liE "c2pa|<metadata" -- "*.svg"` prints nothing).

-------------------------------------------------------------------------------

# Lista de publicación

Una versión solo se considera lista cuando todos los elementos anteriores han
sido completados.

-------------------------------------------------------------------------------

# 18. Future Development

The six planned phases are complete (ARCHITECTURE.md §14).

Every new analysis should integrate seamlessly with the existing project.

-------------------------------------------------------------------------------

# Final Statement

ThurstoneLab is designed to become a reference for teaching
forced-choice measurement through transparent, reproducible and educational software.

Every contributor shares the responsibility of preserving these principles.

-------------------------------------------------------------------------------

# Declaración final

ThurstoneLab aspira a convertirse en una referencia para la enseñanza de la
medición con elección forzada mediante un software transparente, reproducible y
educativo.

Todo desarrollador que contribuya al proyecto comparte la responsabilidad de
preservar estos principios.

-------------------------------------------------------------------------------

End of document.
