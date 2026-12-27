# Manual de ThurstoneLab

**Versión 1.2.0** · [DOI 10.5281/zenodo.25695449](https://doi.org/10.5281/zenodo.25695449) · [English version](ThurstoneLab-manual.md)

ThurstoneLab añade a jamovi dos análisis, en **Thurstone Lab › Elección forzada**:
**Elección forzada thurstoniana**, que analiza sus respuestas, y **Simulación y tamaño
muestral**, que planifica un cuestionario antes de tenerlas. Sirven para cuestionarios en
los que la persona ordena o elige entre las afirmaciones de un bloque en lugar de valorar
cada una.

1. [Qué hace y qué no hace](#1-qué-hace-y-qué-no-hace)
2. [Preparar los datos](#2-preparar-los-datos)
3. [Ejemplo paso a paso](#3-ejemplo-paso-a-paso)
4. [Diseño como texto: otros formatos y bloques enlazados](#4-diseño-como-texto-otros-formatos-y-bloques-enlazados)
5. [Leer los resultados](#5-leer-los-resultados)
6. [Redactar el informe](#6-redactar-el-informe)
7. [Opciones](#7-opciones)
8. [Advertencias y qué hacer](#8-advertencias-y-qué-hacer)
9. [Tiempo y peso](#9-tiempo-y-peso)
10. [Simulación y tamaño muestral](#10-simulación-y-tamaño-muestral)
11. [Referencias](#11-referencias)

## 1. Qué hace y qué no hace

**Hace**

- Declara y revisa el diseño: rasgos, dirección de cada afirmación y bloques de dos,
  tres o cuatro, enlazados o no.
- Lee rangos, afirmaciones en orden, comparaciones pareadas, elecciones más/menos y
  elecciones únicas.
- Estima el modelo IRT thurstoniano (Brown y Maydeu-Olivares, 2011), con el ajuste
  corregido por las comparaciones redundantes (Jansen y Schulze, 2024).
- Da a cada persona una puntuación y un error estándar por rasgo, y los guarda.
- Muestra la precisión de las puntuaciones a lo largo de cada rasgo, y no solo en
  promedio.
- Compara grupos: si los bloques funcionan igual en todos (invarianza y DIF) y cuánto
  difieren sus rasgos.
- Compara el modelo con otros de la misma familia y da utilidades medias.
- Planifica un cuestionario con personas simuladas: la fiabilidad que puede alcanzar un
  diseño, el tamaño de la muestra y la comparación de tamaños de bloque.
- Escribe el modelo para Mplus, como texto. Nunca ejecuta Mplus.
- Explica en lenguaje llano qué significan los resultados y qué conviene revisar.

**No hace**

- Mezclar bloques de distinto tamaño en un mismo análisis.
- Medir lo deseable que es una afirmación. Usa los valores que usted escribe.
- Dar baremos ni puntos de corte. Las puntuaciones son relativas a su muestra.
- Decir qué afirmación de un bloque causa una diferencia entre grupos. Los datos solo
  muestran que el bloque funciona distinto.
- Corregir las puntuaciones guardadas por los bloques que funcionan distinto entre
  grupos.
- Sustituir un cuestionario bien construido. Con pocos rasgos y solo afirmaciones
  positivas, las puntuaciones pueden no comparar bien a las personas aunque el ajuste
  sea excelente.

## 2. Preparar los datos

Una fila por persona. Las columnas dependen de cómo se respondieron los bloques. Con
las afirmaciones 1, 2 y 3 en un bloque, y una persona que prefiere la 2, luego la 1 y
luego la 3:

| Formato | Columnas por bloque | Esa persona |
| --- | --- | --- |
| El rango de cada afirmación | una por afirmación | 2, 1, 3 |
| La afirmación en cada puesto | una por afirmación | 2, 1, 3 |
| Comparaciones pareadas (1–2, 1–3, 2–3) | una por par | 0, 1, 1 (o 2, 1, 1) |
| La más y la menos preferida | 2 | 2, 3 |
| Solo la más preferida | 1 | 2 |

Los dos primeros formatos se parecen y no son lo mismo. En el primero, la columna 1
contiene el rango de la afirmación 1. En el segundo, contiene el número de la
afirmación que quedó primera. Con el orden 3, 1, 2 los rangos son 2, 3, 1 y los
puestos son 3, 1, 2. Los datos no revelan un error aquí.

- El número de una afirmación es su posición en el bloque, empezando por 1.
- En bloques de cuatro, los pares van así: 1–2, 1–3, 1–4, 2–3, 2–4, 3–4.
- En bloques de dos, use *Solo la más preferida* o *Comparaciones pareadas*.
- Una persona con una respuesta ausente o imposible en algún bloque queda fuera de la
  estimación y se cuenta.
- Un rango es un número entero de 1 al tamaño del bloque. Cualquier otro valor (0, 99, 1,5,
  un texto) es imposible: se cuenta por columna bajo la tabla de bloques y esa fila no da
  ninguna comparación en el bloque. Si por error se usan puntuaciones de 1 a 7, casi todas
  las filas quedan marcadas; una fila con 1, 2 y 3 en algún orden no se puede distinguir de
  rangos verdaderos. Si se ordenaron a la vez todas las afirmaciones del cuestionario (de 1
  a 30, por ejemplo), calcule antes el rango de cada una dentro de su bloque.

**Cuántas personas y bloques.** No hay un número fijo. Como guía, el módulo avisa por
debajo de cinco personas por parámetro libre y necesita al menos dos afirmaciones por
rasgo. Mezclar afirmaciones positivas e inversas en un mismo bloque es lo que más
ayuda a recuperar el nivel de cada rasgo.

## 3. Ejemplo paso a paso

El módulo incluye un cuestionario simulado: 1000 personas, 30 afirmaciones, tres
rasgos y diez bloques de tres, con una afirmación inversa en cada bloque.

1. Abra **⋮ → Abrir → Biblioteca de Datos → Thurstone Lab** y elija los bloques de
   tres simulados.
2. Abra **Thurstone Lab › Elección forzada › Elección forzada thurstoniana**.
3. En la caja de cada rasgo, ponga las afirmaciones de una letra (A, B o C). Los
   nombres que terminan en `_r` van en **Afirmaciones inversas** y los demás en
   **Afirmaciones positivas**.
4. Pulse **Generar bloques en orden**. La tabla de bloques debe mostrar 10 bloques,
   cada uno con 1000 filas válidas y *Correcto*. La × de una fila borra ese bloque.
5. Marque **Estimar el modelo y las puntuaciones**. En estos datos el 1 es la primera
   elección, así que deje **Afirmación preferida** como está.

![El ejemplo declarado y sus hallazgos clave](../screenshots/manual-es.png)

Debe ver esto:

| Resultado | Valor |
| --- | --- |
| Ajuste del modelo | χ²(372) = 382, p = .352, CFI = 0.998, RMSEA = 0.005 [0.000, 0.013], SRMR = 0.046 |
| Correlaciones entre rasgos | 0.02 (A–B), 0.02 (A–C), −0.04 (B–C) |
| Cargas estandarizadas | de 0.42 a 0.89 en valor absoluto, cada una en su dirección |
| Fiabilidad de las puntuaciones | 0.64 (A), 0.66 (B), 0.64 (C) |

Los rasgos se simularon sin correlación, así que lo correcto son correlaciones
cercanas a cero. Una fiabilidad cercana a 0.65 basta para describir grupos y no para
decidir sobre una persona.

6. Abra **Puntuaciones** en el panel y marque **Puntuaciones y errores estándar** para
   añadirlas a los datos.
7. Abra **Comparación de modelos** y marque *Utilidades medias* y *Sin rasgos,
   varianzas iguales*. El modelo de medias latentes ajusta igual de bien
   (CFI = 0.998) con menos parámetros; el modelo sin rasgos ajusta mucho peor
   (CFI = 0.307), lo que apoya que los rasgos hacen falta.

### Practicar con datos reales

La biblioteca de datos tiene también cuatro cuestionarios reales: el HEXACO-60 en bloques
de tres, respondido por entre 536 y 549 personas cada uno (Li et al., 2025). Tienen seis
rasgos y 20 bloques. Ponga en la caja de cada rasgo las columnas con su letra (H, E, X, A,
C u O), las que terminan en `_r` en **Afirmaciones inversas**, pulse **Generar bloques en
orden** y estime. Las versiones 1, 3 y 4 dan puntuaciones; la 2 no, porque dos rasgos no se
distinguen, y sirve para ver qué dice entonces el informe. El ajuste es modesto (CFI de
0.80 a 0.89), como suele pasar con respuestas reales. Columnas, valores esperados y
licencia: [`data/README.md`](../../data/README.md).

### Si una afirmación se olvida o se repite

- **En dos listas.** El panel nombra la afirmación y sus listas debajo de las cajas. Quítela
  de una: mientras tanto solo cuenta la primera.
- **En ninguna lista, con los bloques en el orden de las columnas.** Una columna con rangos
  entre las declaradas conserva su lugar en el bloque, marcada *(sin rasgo)*, así que los
  bloques siguientes no se desplazan. En los extremos solo se agrega si completa el último
  bloque.
- **En ninguna lista, con una afirmación de cada rasgo por turno.** Su lugar dependería de su
  rasgo, que no se conoce, así que no se agrega y los bloques siguientes pueden estar mal. El
  panel nombra las columnas que parecen una afirmación olvidada: póngala en su rasgo y genere
  de nuevo.

## 4. Diseño como texto: otros formatos y bloques enlazados

Las cajas leen una columna de rangos por afirmación. Para todo lo demás, elija **Como
texto (cualquier formato de respuesta)** en **Declarar el diseño**. El panel muestra
entonces el editor y las columnas de las respuestas en lugar de las cajas y la lista de
bloques, que se conservan y vuelven si regresa a las cajas:

```
Apertura: o1, o2, -o3
Calma: c1, -c2, c3
Orden: -r1, r2, r3

o1, c1, r1
o2, c2, r2
o3, c3, r3
```

- Una línea por rasgo: su nombre, dos puntos y sus afirmaciones. Un `-` antes de una
  afirmación la marca como inversa.
- Una línea por bloque, con sus afirmaciones en el orden en que se mostraron.
- Los nombres de las afirmaciones son libres: no tienen que ser columnas.
- Los resultados cambian al hacer clic fuera del editor.

Después elija el formato en **Cada bloque tiene** y ponga las columnas en **Columnas de
las respuestas**, bloque tras bloque. El orden de las columnas es lo único que une los
datos con el diseño, así que revise la tabla de bloques antes de seguir. Si el número
de columnas no encaja, no se lee nada y los hallazgos clave dicen cuántas hacen falta.

**Bloques enlazados.** Escriba la afirmación en cada bloque donde aparece y dé una
columna por afirmación *y* bloque. Dos mismas afirmaciones no pueden estar juntas en
dos bloques. Las afirmaciones repetidas llevan el mismo error a varios bloques; el
módulo corrige por ello, mediante simulación, los errores estándar de las
puntuaciones.

**Más/menos con cuatro afirmaciones, y elección única con tres o cuatro.** Estas
respuestas dejan comparaciones sin conocer: quien marca solo la mejor no dice cómo se
comparan las demás. Dejarlas fuera sesgaría los resultados, porque lo que falta
depende de la respuesta (Brown y Maydeu-Olivares, 2012). El módulo las completa a
partir del propio modelo, de 300 a 600 veces, y combina los resultados. El ajuste es
entonces optimista, y los errores estándar son mayores que con rangos completos. Conviene
saber cuatro cosas:

- **Las compleciones no son independientes.** Cada una parte de la anterior. El módulo mide
  cuánto se parecen y dice a cuántas independientes equivalen. Con más/menos equivalen a
  cerca de cien o más; con elección única, a veces a menos de diez en alguna carga. Los
  errores estándar lo tienen en cuenta, pero son aproximados.
- **Las correlaciones entre rasgos son menos seguras.** En simulaciones de elección única en
  bloques de tres, sus intervalos del 95 % contuvieron el valor verdadero 88 veces de cada 100.
- **Hay límites.** Para que una compleción extrema no detenga el cálculo, las varianzas
  únicas se mantienen entre 0.1 y 5, las cargas estandarizadas por debajo de .949 y las
  correlaciones entre rasgos lejos de ±1. Actúan como información previa. Con elección única se alcanzan a
  menudo: no se fíe de cargas cercanas a .949.
- **El error de las puntuaciones no incluye la imputación.** Toma las cargas y los demás
  parámetros como conocidos, igual que con cualquier otro formato.

## 5. Leer los resultados

| Resultado | Pregunta que responde |
| --- | --- |
| Hallazgos clave | ¿Qué se declaró, cómo ajustó y qué hay que corregir? |
| Diseño, bloques y balance | ¿Está bien cada bloque y encajan sus respuestas? |
| Mapa de bloques y matriz de comparaciones | ¿Qué se comparó con qué? |
| Elecciones | ¿Hay alguna comparación en la que casi todos coinciden? |
| Deseabilidad | ¿Qué bloques tienen afirmaciones de deseabilidad muy distinta? |
| Ajuste del modelo | ¿Reproduce el modelo las elecciones? |
| Comparación de modelos | ¿Las explica igual de bien otro modelo? |
| Correlaciones entre rasgos | ¿Cómo se relacionan los rasgos, aparte del formato? |
| Cargas | ¿Mide cada afirmación su rasgo, en su dirección? |
| Utilidades medias | ¿Cuánto atrae cada afirmación, aparte de los rasgos? |
| Residuos | ¿Qué bloques reproduce peor el modelo? |
| Puntuaciones, precisión y perfil | ¿Qué seguridad hay en la puntuación de cada persona? |
| Precisión a lo largo del rasgo | ¿En qué puntuaciones mide bien el cuestionario? |
| Invarianza entre grupos y DIF | ¿Funcionan igual los bloques en todos los grupos? |
| Diferencias entre grupos en los rasgos | ¿Cuánto difieren los grupos? |
| Puntuaciones clásicas y thurstonianas | ¿Cuánto cambia la puntuación corriente el orden y las correlaciones? |

### Cómo está explicado el informe

El informe tiene dos clases de texto:

- **Interpretaciones, el texto que cambia con sus datos.** Se muestran siempre. Después
  de cada tabla, la **interpretación aplicada** da el resultado con sus números, el
  detalle por rasgo, afirmación, bloque, grupo o persona, qué significa, qué permite el
  tamaño de su muestra y qué hacer. Al final, la **decisión sugerida** dice qué uso de las
  puntuaciones es defendible, cuál no lo es todavía, con todos los motivos encontrados, y
  los próximos pasos.
- **Ayudas, el texto fijo.** Son iguales con cualquier dato: antes de cada tabla, qué es el
  resultado, cómo se lee y el error común; debajo de cada gráfico, su objetivo, ejes,
  colores, patrón esperado, señal de alerta y decisión posible.

Cada párrafo y cada punto empieza con un título en negrita que dice de qué trata. En el
**párrafo de métodos** esos títulos separan sus partes; bórrelos si no los necesita en su
artículo.

Las ayudas están activadas al principio. Para un informe más corto, desmarque **Ayudas
(texto fijo)** en **Contenido del reporte**. Las interpretaciones son un apoyo para redactar y revisar, no
sustituyen su juicio sobre el contenido de las afirmaciones.

**¿Son distintas dos personas?** Un error estándar no basta para decirlo. Con un 95 % de
confianza, sus puntuaciones deben separarse unos 2.8 errores estándar (1.96 × √2). Con un
error típico de 0.60 son 1.7 puntos. La interpretación de las puntuaciones da esa
distancia para cada rasgo.

**Deseabilidad declarada y elecciones.** La deseabilidad que usted escribe es un juicio
previo; las elecciones son lo que hicieron las personas. El informe las compara: en un
bloque desequilibrado, la afirmación más deseable puede no ser la preferida. Un bloque
así se revisa en un nuevo piloto; por sí solo no prueba que la deseabilidad moviera las
elecciones.

Las puntuaciones clásicas cuentan los puntos que gana cada rasgo en sus bloques, y sus
correlaciones dependen de cómo se construyeron los bloques. Si todas las afirmaciones
van en la misma dirección, lo que gana un rasgo lo pierde otro: las correlaciones bajan
y las puntuaciones solo describen el orden de los rasgos dentro de una persona. En una
comparación entre una afirmación positiva y una inversa, los dos rasgos ganan el punto
o no lo gana ninguno, lo que sube las correlaciones. Por eso, en el ejemplo, las
correlaciones clásicas van de 0.28 a 0.40, aunque los rasgos se simularon sin
correlación.

### Precisión a lo largo del rasgo

Una sola fiabilidad oculta que un cuestionario puede medir mejor a unas personas que a
otras. La tabla da el error estándar típico de las personas con una puntuación de −2,
−1, 0, 1 y 2, y las puntuaciones que alcanzan una fiabilidad de 0.70. El gráfico dibuja
la línea completa. Si va a usar un punto de corte, mire el error en ese punto. La línea
describe el cuestionario con los parámetros estimados: no incluye el error de
estimarlos.

### Comparación entre grupos

Ponga una variable nominal, como el sexo o el país, en **Grupos que se comparan**. Su
primer nivel es la referencia y los demás se comparan con él. Lea los resultados en este
orden:

1. **Grupos comparados.** El modelo debe poder usarse en cada grupo por separado.
2. **Invarianza entre grupos.** Comprueba si son iguales las cargas y, después, los
   umbrales. Admite que las medias y las desviaciones estándar de los rasgos difieran.
3. **Bloques que funcionan distinto (DIF).** Qué bloques son la causa y cuánto cambian
   las elecciones en personas con los mismos rasgos. Un cambio de 0.10 son 10 personas
   más de cada 100 con la misma elección.
4. **Diferencias entre grupos en los rasgos.** Medias y desviaciones estándar, sin los
   bloques que funcionan distinto. La última columna da la diferencia con todos los
   bloques, para ver cuánto importan esos bloques.

Para probarlo, abra el segundo ejemplo de la biblioteca de datos, *Bloques de elección
forzada simulados en dos grupos*, declárelo como en la sección 3 y ponga `group` en
**Grupos que se comparan**. Solo el bloque 5 debe aparecer para revisar, en los umbrales.
La media del rasgo A es 0.58 más alta en el grupo B; con el bloque 5 incluido sería 0.72.

![Bloques que funcionan distinto en el ejemplo de dos grupos](../screenshots/groups-es.png)

**Hasta dónde se puede confiar**

- Hacen falta al menos 200 personas por grupo, y conviene tener 500 o más. Con 250
  personas por grupo y 30 afirmaciones, 1 de cada 4 comparaciones no fue posible; con 270
  y 60 afirmaciones, no lo fue la mitad.
- En simulaciones de cinco diseños, con bloques de dos, tres y cuatro, 3 comparaciones de
  cada 100 señalaron por error algún bloque que funcionaba igual (4 con 200 personas por
  grupo). Con 500 personas por grupo, un bloque con una afirmación desplazada 0.5 se
  encontró 97 veces de cada 100; con 200, solo 46. Los cambios en una carga se ven peor: una que bajó un 60 % se encontró 87
  veces de cada 100 con 1000 personas por grupo. Los cambios menores, o los grupos más pequeños, se escapan más: no
  encontrar nada no prueba que los grupos sean iguales.
- Los rasgos de dos grupos solo son comparables si la mayoría de los bloques funciona
  igual. Si varios cambian en la misma dirección, las diferencias en los rasgos salen
  sesgadas. Con tres bloques cambiados, los intervalos del 95 % de las medias contuvieron el
  valor verdadero 92 veces de cada 100, y solo 78 con bloques de dos, donde la mitad de esos
  bloques no se encontró. Si se señala la mitad o más, el módulo advierte que no se comparen las
  medias.
- Con tres grupos o más, los valores p de los bloques se ajustan por todas las parejas. Los
  de los contrastes de igualdad y los de las medias no, y una nota lo dice.
- Necesita el orden completo de cada bloque. Con más/menos en bloques de cuatro, o una
  elección única en bloques de tres o cuatro, los grupos no se comparan.
- Las puntuaciones guardadas tratan todos los bloques como iguales. Si un bloque
  funciona distinto, no compare con ellas a personas de grupos diferentes.

## 6. Redactar el informe

El módulo escribe el párrafo de métodos con sus números. Para el ejemplo, un informe
completo podría ser:

> 1000 personas ordenaron 30 afirmaciones de tres rasgos en diez bloques de tres; diez
> afirmaciones eran inversas. Los rangos se recodificaron como 30 comparaciones
> pareadas y se estimó un modelo IRT thurstoniano (Brown y Maydeu-Olivares, 2011) con
> ULSMV en lavaan (Rosseel, 2012), con la sintaxis de ThurMod (Jansen, 2026). Con los
> grados de libertad corregidos por las comparaciones redundantes (Jansen y Schulze,
> 2024), el ajuste fue χ²(372) = 381.78, p = .352, CFI = 0.998, RMSEA = 0.005, IC 90 %
> [0.000, 0.013], SRMR = 0.046. Las cargas estandarizadas fueron de 0.42 a 0.89 en
> valor absoluto. Las puntuaciones fueron la moda de la distribución posterior, con
> una fiabilidad empírica de 0.64, 0.66 y 0.64.

Añada la muestra, cómo se construyeron y equilibraron los bloques y qué afirmaciones
revisó. Si se completaron comparaciones por imputación, dígalo: el párrafo de métodos
lo incluye.

## 7. Opciones

| Opción | Por defecto | Qué hace |
| --- | --- | --- |
| Declarar el diseño | Con cajas | Cajas o texto |
| Afirmaciones por bloque | 3 | 2, 3 o 4, las mismas en todos los bloques |
| Cada bloque tiene | Rangos | Formato de las respuestas (diseño como texto) |
| Orden | Orden de las columnas | Cómo forma los bloques *Generar bloques en orden* |
| Estimar el modelo y las puntuaciones | No | Ejecuta el modelo |
| Afirmación preferida | El número más bajo | Si la primera elección es el 1 o el rango más alto |
| Estimador | ULSMV | ULSMV o WLSMV |
| Nivel de confianza | 95 % | De todos los intervalos salvo el del RMSEA (90 %) |
| Gráficos de correlaciones y de cargas | Sí | Gráficos del modelo |
| Umbrales, residuos | No | Más detalle del modelo |
| Comparación de modelos | No | Medias latentes, umbrales sin restricción y casos II, III y V de Thurstone |
| Distribución, puntuaciones clásicas | Sí | Gráficos de las puntuaciones |
| Precisión, contraste de correlaciones, perfil de una fila | No | Más gráficos de las puntuaciones |
| Precisión a lo largo del rasgo | Sí | Tabla y gráfico del error en cada puntuación |
| Grupos que se comparan | Vacía | Variable nominal; el primer nivel es la referencia |
| Gráficos de las diferencias en los rasgos y por comparación | Sí | Gráficos de la comparación entre grupos |
| Puntuaciones y errores estándar; puntuaciones clásicas | No | Añaden columnas a los datos |
| Deseabilidad de las afirmaciones | Vacía | Una línea por afirmación, como `nombre: valor` |
| Mayor amplitud aceptable | 1 | A partir de la cual un bloque se llama desequilibrado |
| Ayudas (texto fijo) | Sí | Texto que explica cada sección y cada gráfico y no cambia con los datos |
| Resumen de hallazgos clave, balance de las afirmaciones, mapa de bloques, matriz de comparaciones, proporciones de las elecciones | Sí | Secciones del informe sobre el diseño |
| Párrafo de métodos, código R equivalente | Sí | Texto para redactar y repetir el análisis |
| Sintaxis de Mplus (solo texto) | No | El mismo modelo como archivo de entrada de Mplus, una vez estimado aquí. Su primera línea, un comentario, tiene el código R que escribe los datos |

El modelo sin rasgos con covarianzas libres (caso II) solo se estima con bloques
enlazados y hasta 15 afirmaciones. Los de los casos II y III no están identificados con
bloques de dos.

**Qué es la deseabilidad.** Dice lo bien que suena cada afirmación a cualquier persona,
mida el rasgo que mida. No sale de sus datos: unos jueces valoran cada afirmación, por
ejemplo de 1 (suena muy mal) a 5 (suena muy bien), y usted escribe la media de cada una.
Si una afirmación de un bloque suena mucho mejor que las demás, mucha gente la elige por
eso. Es opcional: sin ella no cambia nada más, y con ella no cambian ni el modelo ni las
puntuaciones. Solo señala los bloques que conviene revisar. En **Deseabilidad**, pulse
**Escribir los nombres de las afirmaciones** y escriba cada número después de sus dos
puntos. Los resultados cambian al hacer clic fuera del editor.

## 8. Advertencias y qué hacer

| Advertencia | Qué hacer |
| --- | --- |
| Bloques con empates | Probablemente las afirmaciones no se ordenaron juntas. Revise los bloques |
| Valores imposibles | Revise el formato y el orden de las columnas |
| Respuestas circulares | Se prefirió A sobre B, B sobre C y C sobre A. Esas personas quedan fuera |
| Los datos no determinan estos rasgos | Añada personas, bloques o afirmaciones inversas. No se dan puntuaciones |
| Correlaciones demasiado cercanas a 1 o −1 | El diseño no puede distinguir los rasgos. No se dan puntuaciones |
| Afirmaciones claramente contra su dirección | Compruebe si están en la lista correcta y cómo se codificaron los rangos |
| Varianza única mantenida en 0.05 | La estimación cayó por debajo de cero, o tan cerca que la carga era casi 1, y puede deberse al error de muestreo. Mire esa afirmación con cautela. La advertencia dice si fue en todas las personas o en un grupo; ahí, una diferencia en esa varianza no se puede ver |
| Menos de cinco personas por parámetro | Lea los resultados como provisionales |
| Un grupo con menos de 200 personas, o cuya solución no se puede usar | Ese grupo no se compara. Junte categorías, si tiene sentido, o añada personas |
| El diseño tiene más comparaciones de las que estima el módulo | Hasta 90, o 60 si las respuestas dejan comparaciones sin conocer. Estime una parte de los bloques que tenga todos los rasgos, o el diseño entero en R |
| Demasiados grupos para el diseño | Las comparaciones del diseño por el número de grupos no pueden pasar de 300: con 30 comparaciones, 10 grupos; con 60, 5; con 90, 3. Junte categorías o filtre |
| Más de 20 000 personas | El modelo se estima sin puntuaciones. Para obtenerlas, filtre los datos por partes; cada parte tiene su propia escala |
| Grupos con menos de 500 personas | Solo se encuentran diferencias grandes. No lea su ausencia como una prueba |
| Las puntuaciones incluyen bloques que funcionan distinto entre grupos | No compare con ellas a personas de grupos diferentes. Para las medias, use la tabla de diferencias, que deja fuera esos bloques |
| Rasgos que no alcanzan una fiabilidad de 0.70 en ninguna puntuación | No decida sobre personas concretas en ellos. Añada bloques que informen sobre esos rasgos |
| Deseabilidad declarada desigual | Revise esos bloques en un nuevo piloto. No prueba que la deseabilidad moviera las elecciones |
| La mitad o más de los bloques funciona distinto | No compare las medias de esos grupos |

**Dos errores que ninguna advertencia puede detectar.** Si la primera elección es el
rango más alto y usted no lo indica, el ajuste es el mismo y todas las puntuaciones
salen invertidas. Y si se declaran rangos como puestos, o al revés, los resultados son
erróneos sin ninguna señal.

## 9. Tiempo y peso

Medido el 25 de diciembre de 2026 en un servidor Linux con jamovi 28.21, un núcleo por
análisis. En un portátil con Windows el primer diseño tardó 43 s: un equipo corriente
puede tardar unas cuatro veces más.

| Diseño | Personas | Tiempo |
| --- | --- | --- |
| 10 bloques de tres, rangos completos | 1000 | 12 s |
| Lo mismo, con dos modelos para comparar | 1000 | 20 s |
| 20 bloques de tres, seis rasgos, rangos completos (datos reales) | 540 | 18 a 27 s |
| 6 bloques de cuatro, más/menos | 1000 | 35 a 55 s |
| 10 bloques de tres o 6 de cuatro, elección única | 1000 | 35 a 80 s |
| 10 bloques de tres, dos grupos de 600 | 1200 | 11 s |
| 20 bloques de tres, seis rasgos, dos grupos de 270 (datos reales) | 540 | 1 a 3.5 min |

El tiempo crece deprisa con el tamaño del cuestionario. Medido el 27 de diciembre de 2026 con
respuestas simuladas de 1000 personas, en un servidor parecido; los tiempos más largos son los
de un R sin una biblioteca rápida de matrices:

| Comparaciones | Rangos completos | Elección única |
| --- | --- | --- |
| 30 | 4 s | 1.5 min |
| 60 | 17 a 27 s | 7.5 min |
| 90 | 1 a 5 min | No se estima |

Para detener un análisis en marcha, cambie una opción o elimínelo. Con comparaciones sin
conocer y entre grupos se detiene en unos segundos o, si en ese momento se está estimando un
modelo, cuando termine.

Después, mostrar u ocultar un resultado no vuelve a estimar, salvo en un archivo guardado
que se abrió de nuevo. El módulo para Windows
(`.jmo`) pesa unos 0.95 MB.

**Qué se ha comprobado.** Las cargas, las correlaciones y el ajuste son iguales a los
de ThurMod y lavaan con bloques de dos, tres y cuatro, enlazados o no. Con datos
simulados, los intervalos del 95 % de las puntuaciones contienen el valor verdadero
unas 95 veces de cada 100, y unas 94 si hubo que completar comparaciones
desconocidas. Con las respuestas públicas de 2166 personas a cuatro versiones de un
cuestionario HEXACO-60 en bloques de tres (Li et al., 2025), el módulo dio
puntuaciones en tres. En la cuarta las retuvo, porque dos rasgos no se podían
distinguir. La comparación entre grupos da las mismas diferencias que un modelo conjunto
en lavaan, pero solo se ha probado con grupos simulados y con mitades al azar de datos
reales, no con grupos reales que difieran. Los detalles están en [`validation/`](../../validation/README.md).

## 10. Simulación y tamaño muestral

**Thurstone Lab › Elección forzada › Simulación y tamaño muestral** no necesita datos. Usted
declara un diseño y los valores que supone, y el módulo simula personas que siguen el
modelo. Responde a tres preguntas:

1. **¿Qué fiabilidad puede alcanzar este diseño?** Aparece enseguida. Depende de los
   bloques, las cargas y las direcciones, y no sube con más personas.
2. **¿Cuántas personas necesito?** Marque **Simular muestras**. Para cada tamaño simula 100
   muestras, las estima como el análisis principal y dice si el tamaño es suficiente.
3. **¿Bloques de dos, de tres o de cuatro?** Marque **Comparar bloques de dos, tres y
   cuatro**. Compara el mismo número de afirmaciones en cada tamaño, con bloques enlazados o
   no, según los minutos que ocupan.

![El panel y la fiabilidad alcanzable](../screenshots/simulation-panel.png)

![Resultados por tamaño de muestra](../screenshots/simulation-sample-size.png)

![Comparación de diseños](../screenshots/simulation-designs.png)

**El diseño.** *Regular* lo construye con el número de rasgos, de bloques y de afirmaciones
inversas, con los rasgos equilibrados. *Como texto* lee el suyo, escrito como en la
[sección 4](#4-diseño-como-texto-otros-formatos-y-bloques-enlazados). El diseño regular
también se da como texto, para pegarlo en el análisis principal cuando tenga las respuestas.

**Los valores supuestos deciden el resultado.** Tome las cargas de un piloto o de un
cuestionario parecido, y repita el plan con otras más bajas. La mayor distancia al atractivo
medio dice cuánto difieren las afirmaciones: con 0 todas son igual de atractivas, y con 1,
el valor por defecto, las utilidades medias van de -1 a 1.

**Cuándo es suficiente un tamaño.** Hay tres condiciones, y las dos primeras las fija usted:
al menos el 95 % de las muestras da una solución utilizable, el error típico de cargas y
correlaciones es 0.10 o menos, y los intervalos al 95 % de las cargas contienen el valor
verdadero entre el 91 % y el 98 % de las veces (Muthén y Muthén, 2002). *Dudoso* significa
que las muestras simuladas son pocas para decidir: aumente **Muestras de cada tamaño**.

Con los valores por defecto (30 afirmaciones de tres rasgos en diez bloques de tres, cargas
de 0.45 a 0.85) la fiabilidad media es 0.74, 200 personas no son suficientes y 400 sí.

| Opción | Por defecto | Qué hace |
| --- | --- | --- |
| Rasgos, bloques, afirmaciones inversas, bloques adicionales | 3, 10, 33 %, 0 | Diseño regular |
| Carga estandarizada más baja y más alta | 0.45 y 0.85 | Cargas supuestas, repartidas entre ambas |
| Correlación entre rasgos | 0 | La misma para todos los pares |
| Fiabilidad deseada | 0.70 | Objetivo del diseño |
| Tamaños de muestra a probar | 200, 400, 800 | Hasta seis, de 50 a 5000 |
| Muestras de cada tamaño | 100 | Con menos, el resultado es menos seguro |
| Soluciones utilizables deseadas; mayor error típico | 95 %; 0.10 | Objetivos del tamaño de la muestra |
| Semilla | 2026 | La misma semilla da el mismo resultado |
| Segundos por bloque de dos, tres y cuatro | 10, 17, 26 | Tiempo de respuesta. Son supuestos, no datos de un estudio: escriba los de su piloto |

**Qué cabe esperar.** Esto apareció en las simulaciones hechas para construirlo:

- Con afirmaciones inversas mezcladas en los bloques y 300 personas o más, las cargas salen
  sin sesgo. Con 150 personas, muchas muestras no dieron una solución utilizable.
- Con solo afirmaciones positivas, las correlaciones entre rasgos salen sesgadas incluso con
  1000 personas, la fiabilidad es menor y cada bloque añadido ayuda menos.
- Con pocas personas, el análisis informa de una fiabilidad mayor que la real.

**Qué no puede decir**

- Nada sobre la validez. Las personas simuladas siguen el modelo por construcción, y las
  reales pueden responder sin atención o según la deseabilidad.
- Nada sobre formatos incompletos (más/menos con cuatro, elección única), respuestas
  perdidas o grupos. Supone rangos completos, así que esos diseños necesitan más personas.
- Las personas sintéticas no se guardan en jamovi. El código R equivalente escribe un
  archivo con una muestra parecida.
- No se simulan diseños de más de 120 comparaciones (40 bloques de tres, 20 de cuatro), porque tardarían demasiado.

**Tiempo.** Los tres tamaños por defecto y la comparación tardaron 40 s en el servidor
Linux; cuente con dos o tres minutos en un equipo corriente. Crece deprisa con el diseño:
cada tamaño de 100 muestras tardó cerca de un minuto en el servidor con 60 afirmaciones en
bloques de tres, y de dos a once minutos con 120. Lo más lento son las muestras de pocas
personas, y un tamaño se detiene antes cuando ya no puede ser utilizable ni la mitad de sus
soluciones. Cada tamaño aparece en cuanto está listo, y
cambiar un objetivo no vuelve a simular.

## 11. Referencias

Asparouhov, T., & Muthén, B. (2010). *Simple second order chi-square correction* [Mplus Technical Appendix]. https://www.statmodel.com/download/WLSMV_new_chi21.pdf

Brown, A., & Maydeu-Olivares, A. (2011). Item response modeling of forced-choice questionnaires. *Educational and Psychological Measurement, 71*(3), 460–502. https://doi.org/10.1177/0013164410375112

Brown, A., & Maydeu-Olivares, A. (2012). Fitting a Thurstonian IRT model to forced-choice data using Mplus. *Behavior Research Methods, 44*(4), 1135–1147. https://doi.org/10.3758/s13428-012-0217-x

Frick, S. (2023). Estimating and using block information in the Thurstonian IRT model. *Psychometrika, 88*(4), 1556–1589. https://doi.org/10.1007/s11336-023-09931-8

Jansen, M. T. *ThurMod: Thurstonian CFA and Thurstonian IRT modeling* (Version 1.1.20) [R package]. https://CRAN.R-project.org/package=ThurMod

Jansen, M. T., & Schulze, R. (2024). Linear factor analytic Thurstonian forced-choice models: Current status and issues. *Educational and Psychological Measurement, 84*(4), 660–690. https://doi.org/10.1177/00131644231205011

Lee, P., Joo, S.-H., & Stark, S. (2021). Detecting DIF in multidimensional forced choice measures using the Thurstonian item response theory model. *Organizational Research Methods, 24*(4), 739–771. https://doi.org/10.1177/1094428120959822

Li, M., Zhang, B., Li, L., Sun, T., & Brown, A. (2025). Mixed-keying or desirability-matching in the construction of forced-choice measures? *Organizational Research Methods, 28*(2), 296–329. https://doi.org/10.1177/10944281241229784

Muthén, L. K., & Muthén, B. O. (2002). How to use a Monte Carlo study to decide on sample size and determine power. *Structural Equation Modeling, 9*(4), 599–620. https://doi.org/10.1207/S15328007SEM0904_8

Rosseel, Y. (2012). lavaan: An R package for structural equation modeling. *Journal of Statistical Software, 48*(2), 1–36. https://doi.org/10.18637/jss.v048.i02

La lista completa está en [docs/Bibliography.md](../Bibliography.md).
