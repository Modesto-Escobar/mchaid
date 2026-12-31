# Mejoras pendientes en los comandos de Stata

Apuntadas el 27-12-2026, a raíz de la revisión del paquete de R. Las fuentes de Stata no están en este repositorio.

## Hecho en `mchaid` y `maid` 1.0.1 (31-12-2026)

- `exhaust`: se queda con la mejor partición de la fusión y usa el multiplicador de Biggs et al.
- `maid` con ajuste perfecto: p = 0 (también con `svy` y `permute`).
- Multiplicador de los ordinales con categoría flotante (corregido a la vez en R 0.9.9).

Con muchas categorías nominales (15 o más) el multiplicador de `exhaust` sigue quedándose corto; está explicado en las
ayudas.

## Decisiones que conviene revisar

4. **`minnode`** (leído). Si la mejor variable crea un nodo demasiado pequeño, el nodo no se parte, aunque otra
   variable sirviera. SPSS, en cambio, fusiona las categorías pequeñas.
5. **Predictores ordenados** (comprobado en R). El contraste por defecto es una tendencia lineal, que no ve las
   relaciones no monótonas. `ordtable` lo evita; conviene explicarlo en la ayuda o replantear el valor por defecto.
6. **Multiplicador en nodos profundos** (leído). Usa todas las categorías de la variable, no las presentes en el
   nodo. Es conservador.
7. **Reescritura de la página interactiva** (leído). Borra todos los archivos de `styles/` y `scripts/`, también los
   que no sean de la página. Bastaría con sobrescribir los propios, como hace ahora R.
8. **`respalpha()`** no tiene efecto (ya recogido en el README).
9. **Multiplicador de Stirling con muchas categorías** (leído). Se calcula con la suma alternada, que pierde
   precisión; en R se hace por recurrencia desde la 0.9.7.
