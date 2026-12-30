# Mejoras pendientes en los comandos de Stata

Apuntadas el 27-12-2026, a raíz de la revisión del paquete de R. Los números de línea son los de las copias
instaladas en `ado/plus/m/` (`mchaid.ado` 2.3 y `maid.ado` 1.0); pueden no coincidir con las fuentes.

"Comprobado" quiere decir ejecutado en Stata 19; "leído", deducido del código.

## A. Dan resultados erróneos

### 1. `exhaust` (comprobado)

`mchaid.ado` 5284 (fusión) y 5394, 5414, 5422 (multiplicador); `maid.ado` 4827 y 4937, 4957, 4965.
Viene de `chaid.ado`.

Qué pasa:

- Fusiona hasta dos grupos y solo contrasta esa última partición, así que siempre sale binario.
- El multiplicador usa el número de grupos `g` y no el de categorías originales `C`, y las fórmulas de nominales y
  ordinales están cambiadas. A un predictor nominal le toca `g(g-1)/2 = 1`: no hay ajuste.

Efecto: con puro ruido y 15 categorías parte el nodo en 99 de 100 casos. Con cuatro categorías claramente distintas
da 2 ramas (riesgo 0,557) en lugar de 4 (riesgo 0,217).

Cómo está resuelto en R 0.9.7 (`R/grow.R`, `.bonferroni()` en `R/tests.R`):

- En cada etapa de la fusión, incluida la inicial, calcular el contraste de la partición; quedarse con la de menor
  p (empates: menor AICc y, si persiste, menos grupos).
- Multiplicador: nominal `C(C²-1)/6`; ordinal `C(C-1)/2`; ordinal con perdidos flotantes `(C-1)²`.
- Con `forcevars`, si la mejor partición no es significativa, seguir fusionando hasta dos grupos.

Dos avisos:

- El documento de algoritmos de IBM SPSS imprime `C(C²-1)/2` para las nominales, que no cuadra con su propia
  definición (suma de las parejas comparadas). En R se ha usado `/6`.
- Aun corregido, con muchas categorías nominales el multiplicador de Biggs se queda corto. En simulaciones con
  respuesta binaria y sin asociación (alfa 0,05): 3 % hasta 8 categorías, 11 % con 15, 23 % con 20.

### 2. `maid` con ajuste perfecto (comprobado)

Contraste de fusión hacia `maid.ado` 4740-4800 y de corte hacia 5083.

Cuando no hay varianza dentro de los grupos, `regress` deja `e(F)` en missing y se toma p = 1. Los grupos con
medias distintas se fusionan y una variable que explica la respuesta a la perfección no parte el nodo.

Propuesta: si `e(F)` es missing porque la suma de cuadrados residual es nula y la del modelo no, poner p = 0.
Revisar después que las tablas y el gráfico escriban bien una F infinita.

### 3. Multiplicador de ordinales con perdidos (comprobado)

`mchaid.ado` 5420; `maid.ado` 4963.

La rama `selecttype[cols(selecttype)] == "f"` tiene la fórmula de Kass para la categoría flotante, pero no se
ejecuta nunca: la rama anterior, `selecttype[1] == "o"`, la captura antes. Con C = 4 y g = 3 da multiplicador 3 en
vez de 5.

Arreglo: comprobar primero la rama `"f"`. La fórmula es `comb(C-2, g-2) + g*comb(C-2, g-1)`.

**Tampoco está en R**: conviene cambiarlo en los dos a la vez.

## B. Decisiones que conviene revisar

4. **`minnode`** (leído; `mchaid.ado` 5727, `maid.ado` 5255). Si la mejor variable crea un nodo demasiado pequeño,
   el nodo no se parte, aunque otra variable sirviera. SPSS, en cambio, fusiona las categorías pequeñas.
5. **Predictores ordenados** (comprobado en R). El contraste por defecto es una tendencia lineal, que no ve las
   relaciones no monótonas. `ordtable` lo evita; conviene explicarlo en la ayuda o replantear el valor por defecto.
6. **Multiplicador en nodos profundos** (leído). Usa todas las categorías de la variable, no las presentes en el
   nodo. Es conservador.
7. **Reescritura de la página interactiva** (leído; `mchaid.ado` 1825-1834, `maid.ado` 1713-1722). Borra todos los
   archivos de `styles/` y `scripts/`, también los que no sean de la página. Bastaría con sobrescribir los propios,
   como hace ahora R.
8. **`respalpha()`** no tiene efecto (ya recogido en el README).

## Comprobación tras los cambios

Repetir la comparación con R en las configuraciones del README, con `exhaust`, y añadir: un `maid` con ajuste
perfecto y un predictor ordinal con perdidos. Actualizar entonces el apartado «Validation against Stata» del README
y la ayuda de `exhaust` en `man/mchaid.Rd`.
