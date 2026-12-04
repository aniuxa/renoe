# Procesar contribucion economica y de trabajo no remunerado al hogar

A partir de variables laborales previamente construidas, genera el
ingreso ocupacional individual deflactado, agregados del hogar,
indicadores per capita y quintiles ponderados de ingreso y trabajo no
remunerado.

## Uso

``` r
procesar_contribucion_hogar(data)
```

## Argumentos

- data:

  Un data frame que contenga, al menos, las variables `ingocup_imp`,
  `ipc`, `hrsocup`, `t_trabajo_hogar_armonizado`, `t_total_instrumento`,
  `folio2`, `tam_hog`, `relative` y `fac`.

## Valor

Un data frame con variables derivadas sobre contribucion economica y
trabajo no remunerado en el hogar, junto con quintiles ponderados
etiquetados.

## Detalles

Los quintiles de ingreso del hogar usan una observacion y factor por
hogar, ordenados por ingreso del hogar per capita. Los cortes ponderados
conservan el comportamiento de dineq 0.1.0; los empates permanecen
juntos. El ingreso y las horas del hogar excluyen al servicio domestico
y sus familiares (`relative == 7`), igual que el tamano del hogar. Estas
personas no reciben indicadores del hogar empleador, pues su propio
hogar no esta identificado. Para calcular correctamente ingresos, horas
y cortes, proporcione todos los integrantes y hogares del trimestre
antes de filtrar la poblacion de analisis.

## Ver también

Other procesamiento_enoe:
[`.armonizar_sinco_enoe_core()`](https://aniuxa.github.io/renoe/reference/dot-armonizar_sinco_enoe_core.md),
[`armonizar_carreras_enoe()`](https://aniuxa.github.io/renoe/reference/armonizar_carreras_enoe.md),
[`calcular_desajuste_estadistico()`](https://aniuxa.github.io/renoe/reference/calcular_desajuste_estadistico.md),
[`calcular_desajuste_horizontal()`](https://aniuxa.github.io/renoe/reference/calcular_desajuste_horizontal.md),
[`crear_folios()`](https://aniuxa.github.io/renoe/reference/crear_folios.md),
[`imputa_ingocup()`](https://aniuxa.github.io/renoe/reference/imputa_ingocup.md),
[`ipc_enoe()`](https://aniuxa.github.io/renoe/reference/ipc_enoe.md),
[`procesar_clases_damian()`](https://aniuxa.github.io/renoe/reference/procesar_clases_damian.md),
[`procesar_cuidado_extra()`](https://aniuxa.github.io/renoe/reference/procesar_cuidado_extra.md),
[`procesar_estudio_trabajo()`](https://aniuxa.github.io/renoe/reference/procesar_estudio_trabajo.md),
[`procesar_libro1()`](https://aniuxa.github.io/renoe/reference/procesar_libro1.md),
[`procesar_tiempo()`](https://aniuxa.github.io/renoe/reference/procesar_tiempo.md),
[`procesar_variables_enoe()`](https://aniuxa.github.io/renoe/reference/procesar_variables_enoe.md),
[`procesar_vars_hogar()`](https://aniuxa.github.io/renoe/reference/procesar_vars_hogar.md),
[`procesar_vars_laborales()`](https://aniuxa.github.io/renoe/reference/procesar_vars_laborales.md),
[`procesar_vars_sociodemo()`](https://aniuxa.github.io/renoe/reference/procesar_vars_sociodemo.md),
[`reglas_enoe()`](https://aniuxa.github.io/renoe/reference/reglas_enoe.md),
[`sinco2019_to_sinco2011()`](https://aniuxa.github.io/renoe/reference/sinco2019_to_sinco2011.md)

## Ejemplos

``` r
if (FALSE) { # \dontrun{
datos <- datos |>
  renoe::procesar_vars_laborales() |>
  renoe::procesar_contribucion_hogar()
} # }
```
