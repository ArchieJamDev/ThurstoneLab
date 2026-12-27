# Logo and icon

*Versión en español más abajo.*

The mark is a forced-choice block of three statements: the one that describes the person most
(amber, plus), the one that describes them least (blue, minus) and the one left without a mark.

| File | Use |
|------|-----|
| [`jamovi/icons/thurstonelab.svg`](../../jamovi/icons/thurstonelab.svg) | Icon of the *Thurstone Lab* menu in the Analyses ribbon of jamovi |
| [`thurstonelab-icon.svg`](thurstonelab-icon.svg) | Icon of the module, 256 px, for web pages |
| [`thurstonelab-logo.svg`](thurstonelab-logo.svg) | Logo on a light background |
| [`thurstonelab-logo-dark.svg`](thurstonelab-logo-dark.svg) | Logo on a dark background |
| [`build_logo.py`](build_logo.py) | Draws the four files |

## The icon in jamovi

jamovi explains its rules in [Module icons](https://dev.jamovi.org/api/module-icons). This is
how the icon follows them:

| What jamovi asks | In ThurstoneLab |
|------------------|-----------------|
| An SVG file in `jamovi/icons/` | `jamovi/icons/thurstonelab.svg` |
| `menuIcons` in `jamovi/0000.yaml`, with the path from `jamovi/` | `Thurstone Lab: icons/thurstonelab.svg` |
| A key equal to `menuGroup`, capital letters included | `Thurstone Lab`, the group of both analyses |
| `viewBox="0 0 74 44"`, with the drawing inside | Drawing from 13 to 61 across and from 2 to 42 down |
| The colours of the Analyses ribbon | Blue `#6B9DE8`, orange `#E6AC40`, grey `#9F9F9F` and white `#FFFFFF` |
| No text, fine detail, scripts, bitmaps or external resources | Only rectangles and lines |
| No extra metadata | None |

jamovi shows the icon from version 28.21, the minimum of this module.

If jamovi shows its generic icon, check that the key of `menuIcons` is the same as `menuGroup` in
`jamovi/tfc.a.yaml` and `jamovi/tfplan.a.yaml`. Build the module again after changing the icon.

## Changing the drawing

1. Edit `build_logo.py`, not the SVG files.
2. Run `python3 docs/logo/build_logo.py` from the root of the repository.
3. Check that the SVG files have no metadata. This must print nothing:
   `git grep -liE "c2pa|<metadata" -- "*.svg"`

In the logo, the mark runs from the top of the name to the bottom of the tagline and never beyond
them (`TOP` and `BOTTOM` in the script).

---

## Versión en español

El símbolo es un bloque de elección forzada con tres afirmaciones: la que más describe a la
persona (ámbar, más), la que menos (azul, menos) y la que queda sin marcar.

| Archivo | Uso |
|---------|-----|
| [`jamovi/icons/thurstonelab.svg`](../../jamovi/icons/thurstonelab.svg) | Icono del menú *Thurstone Lab* en la cinta Análisis de jamovi |
| [`thurstonelab-icon.svg`](thurstonelab-icon.svg) | Icono del módulo, de 256 px, para páginas web |
| [`thurstonelab-logo.svg`](thurstonelab-logo.svg) | Logo sobre fondo claro |
| [`thurstonelab-logo-dark.svg`](thurstonelab-logo-dark.svg) | Logo sobre fondo oscuro |
| [`build_logo.py`](build_logo.py) | Dibuja los cuatro archivos |

### El icono en jamovi

jamovi explica sus indicaciones en [Module icons](https://dev.jamovi.org/api/module-icons). Así
las cumple el icono:

| Lo que pide jamovi | En ThurstoneLab |
|--------------------|-----------------|
| Un archivo SVG en `jamovi/icons/` | `jamovi/icons/thurstonelab.svg` |
| `menuIcons` en `jamovi/0000.yaml`, con la ruta desde `jamovi/` | `Thurstone Lab: icons/thurstonelab.svg` |
| Una clave igual a `menuGroup`, también en las mayúsculas | `Thurstone Lab`, el grupo de los dos análisis |
| `viewBox="0 0 74 44"`, con el dibujo dentro | Dibujo de 13 a 61 a lo ancho y de 2 a 42 a lo alto |
| Los colores de la cinta Análisis | Azul `#6B9DE8`, naranja `#E6AC40`, gris `#9F9F9F` y blanco `#FFFFFF` |
| Sin texto, detalles finos, scripts, imágenes ni recursos externos | Solo rectángulos y líneas |
| Sin metadatos de más | Ninguno |

jamovi muestra el icono desde la versión 28.21, la mínima de este módulo.

Si jamovi muestra su icono genérico, compruebe que la clave de `menuIcons` es igual a `menuGroup`
en `jamovi/tfc.a.yaml` y `jamovi/tfplan.a.yaml`. Compile de nuevo el módulo después de cambiar el
icono.

### Cambiar el dibujo

1. Edite `build_logo.py`, no los archivos SVG.
2. Ejecute `python3 docs/logo/build_logo.py` desde la raíz del repositorio.
3. Compruebe que los SVG no llevan metadatos. Esto no debe mostrar nada:
   `git grep -liE "c2pa|<metadata" -- "*.svg"`

En el logo, el símbolo va de lo más alto del nombre a lo más bajo del eslogan, sin sobresalir
(`TOP` y `BOTTOM` en el script).
