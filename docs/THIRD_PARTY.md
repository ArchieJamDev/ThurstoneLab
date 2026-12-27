# Third-party components

ThurstoneLab is distributed under the GNU General Public License, version 3 or
later (GPL-3.0-or-later). The
compiled module (`.jmo`) includes the components below. The R packages that it uses are
dependencies, listed in `DESCRIPTION`.

## Ace editor, through the npm package `brace`

- Used by `jamovi/js/text-editor.js` for the texts of several lines.
- Package: `brace` 0.11.1, a build of the Ace editor for browserify. Copyright 2013
  Thorsten Lorenz. MIT licence.
- Ace: Ajax.org B.V. BSD-3-Clause licence.
- Source: `https://registry.npmjs.org/brace/-/brace-0.11.1.tgz`, SHA-1
  `4896fcc9d544eef45f4bb7660db320d3b379fe58`.

`jamovi/js/node_modules/brace` holds, unchanged, the files of that package that the
editor needs, so that the module builds from a fresh clone: `package.json`, `LICENSE`,
`README.md`, `index.js` and `mode/text.js`.

## Real example data (HEXACO-60)

- `data/thurstonelab_hexaco_v1.csv` to `v4.csv`, also in the `.jmo`.
- From the R package `autoFC` 1.0.0.1100 (Mengtong Li, Tianjun Sun, Bo Zhang),
  GPL (>= 3): responses of the study by Li, Zhang, Li, Sun and Brown (2025),
  https://doi.org/10.1177/10944281241229784.
- Changed: ranks instead of most and least preferred, new column names, persons without
  answers left out. Only item numbers of the HEXACO-60 are included, not their text.
