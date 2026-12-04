# Obtener metadatos de versiones de cuestionarios ENOE por trimestre

Consulta la informacion sobre que versiones de cuestionarios (COE, SDEM,
FD) corresponden a un trimestre especifico de la ENOE.

## Uso

``` r
info_trimestre(anio, trimestre)
```

## Argumentos

- anio:

  Año del trimestre (2005-2026). Debe ser un valor numerico entre 2005 y
  2026.

- trimestre:

  Numero del trimestre (1-4). Donde 1 = ENE-MAR, 2 = ABR-JUN, 3 =
  JUL-SEP, 4 = OCT-DIC.

## Valor

Un data.frame con 6 columnas:

- trimestre:

  Codigo del trimestre (ej. "t105")

- coe_tipo:

  Tipo de cuestionario COE ("ampliado" o "basico")

- coe_v:

  Version del cuestionario COE (ej. "v1", "v2")

- sdem_v:

  Version del cuestionario SDEM

- fd:

  Version del file descriptor

- encoding:

  Codificacion de origen; `mixta` indica CSV SDEM alterado y
  recuperacion de texto desde DBF

Retorna NULL si no se encuentra informacion para el trimestre
especificado. Una version documental sin confirmar se indica con `NA`;
el tipo de cuestionario puede estar disponible aunque falte esa version.

## Ver también

Other descarga_documenta_enoe:
[`carga_enoe()`](https://aniuxa.github.io/renoe/reference/carga_enoe.md),
[`descarga_enoe()`](https://aniuxa.github.io/renoe/reference/descarga_enoe.md),
[`descargar_cuestionarios()`](https://aniuxa.github.io/renoe/reference/descargar_cuestionarios.md),
[`fusion_enoe()`](https://aniuxa.github.io/renoe/reference/fusion_enoe.md)

## Ejemplos

``` r
# Consultar informacion para el primer trimestre de 2020
info_trimestre(2020, 1)
#>    trimestre coe_tipo coe_v sdem_v fd encoding
#> 61      t120 ampliado    v5     v4 v1    UTF-8

# Consultar informacion para el tercer trimestre de 2015
info_trimestre(2015, 3)
#>    trimestre coe_tipo coe_v sdem_v fd encoding
#> 43      t315   basico    v4     v3 v1   latin1
```
