# Descargar cuestionarios tecnicos de la ENOE

Descarga automaticamente los cuestionarios en PDF y los descriptores de
archivos (FD) correspondientes a un trimestre especifico de la ENOE,
basandose en la informacion de versiones. Los archivos se almacenan en
una carpeta unica con nombre `docs_{anio}_{trim}` dentro del directorio
especificado. Si alguna version documental no esta confirmada, emite una
advertencia y descarga solo los documentos cuya version esta
identificada.

## Uso

``` r
descargar_cuestionarios(
  anio,
  trimestre,
  destino = "cuestionarios",
  sobrescribir = FALSE
)
```

## Argumentos

- anio:

  Año del trimestre (2005-2024). Debe ser un valor numerico entre 2005 y
  2024.

- trimestre:

  Numero del trimestre (1-4). Donde 1 = ENE-MAR, 2 = ABR-JUN, 3 =
  JUL-SEP, 4 = OCT-DIC.

- destino:

  Directorio base donde se guardaran los archivos. Por defecto,
  "cuestionarios".

- sobrescribir:

  Logico. ?Deben sobrescribirse los archivos existentes? (FALSE por
  defecto).

## Valor

Vector invisible con las rutas de los archivos descargados.

## Ver también

Other descarga_documenta_enoe:
[`carga_enoe()`](https://aniuxa.github.io/renoe/reference/carga_enoe.md),
[`descarga_enoe()`](https://aniuxa.github.io/renoe/reference/descarga_enoe.md),
[`fusion_enoe()`](https://aniuxa.github.io/renoe/reference/fusion_enoe.md),
[`info_trimestre()`](https://aniuxa.github.io/renoe/reference/info_trimestre.md)

## Ejemplos

``` r
if (FALSE) { # \dontrun{
descargar_cuestionarios(2020, 1)
descargar_cuestionarios(2019, 2, sobrescribir = TRUE)
descargar_cuestionarios(2018, 3, destino = "documentacion_enoe")
} # }
```
