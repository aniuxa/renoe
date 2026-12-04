# Corrección de hogares y productos Shiny · 3 de diciembre de 2026

La auditoría del proyecto Desvinculación identificó que `tam_hog` excluía
`relative == 7`, pero el ingreso y las horas sumaban todos los registros del
folio. Esa categoría identifica al servicio doméstico y sus familiares. Se
excluyen de ambos agregados y de las distribuciones de hogar; sus indicadores
del hogar empleador son faltantes porque su propio hogar no está identificado.
Los demás residentes se conservan conforme a la clasificación de parentesco.

El ingreso del hogar es la suma del ingreso ocupacional imputado y deflactado
de sus integrantes. Para el quintil de hogar se divide entre el tamaño del
hogar y se usa un factor por hogar. Para el quintil de ingreso sin ego se
resta el ingreso de la persona, se divide entre el tamaño total del hogar y
se ponderan las personas integrantes. Los cortes se calculan por trimestre
completo antes de seleccionar poblaciones analíticas. Las horas armonizadas
y del instrumento también se suman exclusivamente entre integrantes. Los
faltantes de parentesco no se imputan: la función exige identificarlos.
La revisión posterior detectó la misma inclusión en `procesar_cuidado_extra()`:
se excluyen de conteos de integrantes, adultos y adolescentes, horas de trabajo
de adultos y horas de cuidado de adolescentes. Sus indicadores calculados por
esta función también quedan faltantes para la categoría 7.
Cuando hay adolescentes y ninguna medición de sus horas de cuidado está
disponible, el agregado de horas permanece faltante en lugar de tomar cero.

## Contraste reproducible

`tools/validar_hogar_desvinculacion.R` reconstruye los agregados y quintiles
independientemente con `dineq::ntiles.wtd`, como el script de Desvinculación,
y los compara con la implementación de `renoe` basada en Hmisc. El script
requiere instalar por separado el paquete archivado dineq para esta auditoría;
no es una dependencia del paquete. Se usaron los Parquet transversales previos
de `paneles_20260922_renoe_0_3_0/transversales/parquet_pini`:

| Trimestre | Registros | Integrantes | Servicio/familiares | Hogares |
| --- | ---: | ---: | ---: | ---: |
| 2024-T1 | 415 490 | 415 273 | 217 | 125 185 |
| 2025-T1 | 412 079 | 411 895 | 184 | 124 297 |

Coincidieron, para todos los integrantes, ingreso del hogar, ingreso per
cápita y su quintil, ingreso sin ego y su quintil, horas armonizadas y del
instrumento, horas per cápita y su quintil. Se verificaron los faltantes de
esos indicadores para la categoría 7. La comparación es con una reconstrucción
independiente de la misma definición. El recálculo longitudinal completo de
Desvinculación terminó después: en 500 275 registros de miembros con panel
completo, el ingreso agregado cambió en 1 579, el quintil con ego en 1 740 y
el quintil sin ego en 3 809; 464 registros de servicio o familiares quedaron
sin quintiles. Son registros persona-panel, no personas u hogares únicos. Este
resumen compara con los resultados históricos de ese proyecto.

`tools/cotejar_desvinculacion_2025t1.R` une el recálculo guardado de
Desvinculación con la candidata por claves de persona-panel para el panel 81,
iniciado en 2025-T1. En los 9 614 registros, incluidos ocho de servicio o
familiares, coincidieron los ingresos totales y per cápita del hogar, el
ingreso sin ego y ambos quintiles, incluidos sus faltantes. El cotejo directo
no cubre todos los paneles de la serie.

En 2025-T1, `tools/validar_cuidado_sin_servicio.R` cotejó además, con cálculos
independientes por hogar, número de integrantes y adultos, horas laborales de
adultos y horas de cuidado amplio y directo de adolescentes: las cinco medidas
coincidieron para integrantes y quedaron faltantes para la categoría 7.

Las columnas históricas de los Parquet provienen de renoe 0.3.0: su comparación
con la candidata mezcla además otras diferencias entre versiones y no debe
atribuirse exclusivamente a esta corrección. Los cortes modificados pueden
cambiar la asignación de hogares sin servicio doméstico.

## Consecuencias para Shiny

Los trimestres procesados alimentan paneles, paneles clasificados, exportaciones
RDS y DTA, catálogos y manifiestos de la aplicación. La actualización del
paquete no regenera esos productos. Para cada publicación afectada se requiere
reprocesar o reconstruir los indicadores en trimestres completos, validar el
resultado, reconstruir y auditar los paneles y clasificaciones dependientes,
generar nuevas exportaciones, inventarios y hashes, y probar un bundle nuevo
en staging. Conservar los datos previos y registrar procedencia y cambios de
quintil. Revisar también resultados, tablas y productos académicos que consuman
estas variables. Identificar la versión del manifiesto realmente desplegado
antes de determinar la serie y los archivos exactos por sustituir.

La copia local de `shiny_enoe/R/manifiesto.R` también restringe explícitamente
la versión del paquete a la línea 0.3.1 (`^0[.]3[.]1([.][0-9]+)?$`). Un bundle
que declare 0.3.4 será rechazado hasta adaptar y probar ese contrato; no debe
falsearse la versión ni el hash para hacerlo pasar. La identificación de esta
copia local no acredita que sea idéntica a la aplicación desplegada.

Este documento no certifica una actualización de Shiny ni una publicación:
ningún producto anterior se ha sobrescrito por esta corrección. Véase
`processes/P08-bundle-shiny.md` para el despliegue y rollback.
