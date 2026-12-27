# ThurstoneLab Bibliography

**Complete APA 7th edition reference list of every source cited by
ThurstoneLab.**

Inside jamovi, the tables cite their sources in jamovi's native numbered
format (`jamovi/00refs.yaml` + `refs:`). jamovi's reference renderer fixes that
format and only shows it under `Table` results. Where the report text names a
source, it says "see References" instead of a bracket number, because jamovi
assigns the number at render time. This page is the authoritative APA 7th
edition list (CODE_STYLE.md §21). Every source of `jamovi/00refs.yaml` is here, and
every source that the report names is in `jamovi/00refs.yaml`; a test checks both.
The opposite does not hold: this page also lists sources that jamovi never shows,
because only the manual, the source code or the example data cite them. They are
marked with †.

---

# Bibliografía de ThurstoneLab

**Lista completa, en formato APA 7.ª edición, de todas las fuentes que cita
ThurstoneLab.**

Dentro de jamovi, las tablas citan sus fuentes en el formato numerado
nativo de jamovi (`jamovi/00refs.yaml` + `refs:`). El visor de referencias de
jamovi fija ese formato y solo lo muestra bajo resultados de tipo `Table`.
Cuando el texto del informe nombra una fuente, dice "vea Referencias" en lugar
de un número entre corchetes, porque jamovi asigna ese número al mostrar el
resultado. Esta página es la lista autorizada en APA 7.ª edición (CODE_STYLE.md
§21). Cada fuente de `jamovi/00refs.yaml` está aquí, y cada fuente que nombra el
informe está en `jamovi/00refs.yaml`; una prueba comprueba ambas cosas. Lo contrario
no se cumple: esta página incluye además fuentes que jamovi nunca muestra, porque solo
las citan el manual, el código fuente o los datos de ejemplo. Van marcadas con †.

---

## Forced-choice measurement

Brown, A., & Maydeu-Olivares, A. (2011). Item response modeling of forced-choice questionnaires. *Educational and Psychological Measurement, 71*(3), 460–502. https://doi.org/10.1177/0013164410375112

† Brown, A., & Maydeu-Olivares, A. (2012). Fitting a Thurstonian IRT model to forced-choice data using Mplus. *Behavior Research Methods, 44*(4), 1135–1147. https://doi.org/10.3758/s13428-012-0217-x

Bürkner, P.-C., Schulte, N., & Holling, H. (2019). On the statistical and practical limitations of Thurstonian IRT models. *Educational and Psychological Measurement, 79*(5), 827–854. https://doi.org/10.1177/0013164419832063

Frick, S. (2023). Estimating and using block information in the Thurstonian IRT model. *Psychometrika, 88*(4), 1556–1589. https://doi.org/10.1007/s11336-023-09931-8

Jansen, M. T., & Schulze, R. (2024). Linear factor analytic Thurstonian forced-choice models: Current status and issues. *Educational and Psychological Measurement, 84*(4), 660–690. https://doi.org/10.1177/00131644231205011

Lee, P., Joo, S.-H., & Stark, S. (2021). Detecting DIF in multidimensional forced choice measures using the Thurstonian item response theory model. *Organizational Research Methods, 24*(4), 739–771. https://doi.org/10.1177/1094428120959822

Maydeu-Olivares, A., & Böckenholt, U. (2005). Structural equation modeling of paired-comparison and ranking data. *Psychological Methods, 10*(3), 285–304. https://doi.org/10.1037/1082-989X.10.3.285

Thurstone, L. L. (1927). A law of comparative judgment. *Psychological Review, 34*(4), 273–286. https://doi.org/10.1037/h0070288

Yousfi, S. (2020). Person parameter estimation for IRT models of forced-choice data: Merits and perils of pseudo-likelihood approaches. In M. Wiberg et al. (Eds.), *Quantitative Psychology* (Springer Proceedings in Mathematics & Statistics, Vol. 322). Springer. https://doi.org/10.1007/978-3-030-43469-4_3

## Model fit and estimation

Asparouhov, T., & Muthén, B. (2010). *Simple second order chi-square correction* [Mplus Technical Appendix]. https://www.statmodel.com/download/WLSMV_new_chi21.pdf

Chen, F. F. (2007). Sensitivity of goodness of fit indexes to lack of measurement invariance. *Structural Equation Modeling, 14*(3), 464–504. https://doi.org/10.1080/10705510701301834

† Geyer, C. J. (1992). Practical Markov chain Monte Carlo. *Statistical Science, 7*(4), 473–483. https://doi.org/10.1214/ss/1177011137

Hu, L., & Bentler, P. M. (1999). Cutoff criteria for fit indexes in covariance structure analysis: Conventional criteria versus new alternatives. *Structural Equation Modeling, 6*(1), 1–55. https://doi.org/10.1080/10705519909540118

Muthén, L. K., & Muthén, B. O. (2002). How to use a Monte Carlo study to decide on sample size and determine power. *Structural Equation Modeling, 9*(4), 599–620. https://doi.org/10.1207/S15328007SEM0904_8

Rubin, D. B. (1987). *Multiple imputation for nonresponse in surveys*. Wiley. https://doi.org/10.1002/9780470316696

† Savalei, V., & Kolenikov, S. (2008). Constrained versus unconstrained estimation in structural equation modeling. *Psychological Methods, 13*(2), 150–170. https://doi.org/10.1037/1082-989X.13.2.150

## Software

The module estimates with them, and the R code that the report shows uses them
too.

Jansen, M. T. (2026). *ThurMod: Thurstonian CFA and Thurstonian IRT modeling* (Version 1.1.20) [R package]. https://CRAN.R-project.org/package=ThurMod

Rosseel, Y. (2012). lavaan: An R package for structural equation modeling. *Journal of Statistical Software, 48*(2), 1–36. https://doi.org/10.18637/jss.v048.i02

## Example data

The four HEXACO-60 datasets of the Data Library hold the answers of the study by Li et
al. (2025).

† Ashton, M. C., & Lee, K. (2009). The HEXACO-60: A short measure of the major dimensions of personality. *Journal of Personality Assessment, 91*(4), 340–345. https://doi.org/10.1080/00223890902935878

† Li, M., Zhang, B., Li, L., Sun, T., & Brown, A. (2025). Mixed-keying or desirability-matching in the construction of forced-choice measures? *Organizational Research Methods, 28*(2), 296–329. https://doi.org/10.1177/10944281241229784
