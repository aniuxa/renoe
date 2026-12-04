#' Cargar microdatos de la ENOE
#'
#' Descarga, extrae y carga las tablas de microdatos de la Encuesta Nacional de Ocupacion y Empleo (ENOE)
#' para un trimestre especifico. Incluye la correccion automatica del archivo defectuoso de hogares
#' del primer trimestre de 2022. Las tablas disponibles son: vivienda (viv), hogar (hog), sociodemografica (sdem)
#' y los dos componentes del cuestionario de ocupacion (coe1 y coe2).
#'
#' @encoding UTF-8
#' @param anio Año del trimestre (2005-2026)
#' @param trimestre Numero del trimestre (1-4), donde:
#'   \itemize{
#'     \item 1 = Enero-Marzo
#'     \item 2 = Abril-Junio
#'     \item 3 = Julio-Septiembre
#'     \item 4 = Octubre-Diciembre
#'   }
#' @param list Logico. Si TRUE, devuelve una lista con los data frames. Si FALSE (por defecto), los objetos se cargan al entorno global.
#' @param rapida Logico. Si TRUE, omite el etiquetado de variables (mas rapido).
#' @param intentos Numero maximo de intentos de descarga (por defecto = 3).
#' @param timeout_sec Tiempo maximo de espera por intento en segundos (por defecto = 300).
#' @param verificar_url Logico. Si TRUE, permite la URL alternativa conocida de 2018-T2 a partir del segundo intento.
#' @param cache Logico. Si TRUE (por defecto), reutiliza datos descargados previamente si existen.
#' @param prefijo Cadena opcional para el prefijo de los archivos ("enoe" o "enoen"). Si no se indica, se detecta automaticamente.
#'
#' @return Si \code{list = TRUE}, devuelve una lista con las cinco tablas. Si \code{list = FALSE}, las tablas se cargan
#' al entorno global con nombres como \code{viv2023_t1}, \code{hog2023_t1}, etc.
#'
#' @details
#' Esta funcion combina varias operaciones comunes al trabajar con microdatos de la ENOE:
#' descarga, extraccion del ZIP, lectura, estandarizacion de identificadores y aplicacion de etiquetas.
#' Para 2022-T1 combina el HOG urbano ubicado en la raiz del ZIP con el HOG
#' rural distribuido en `conjunto_de_datos/` y armoniza los codigos de mes del
#' segundo componente.
#' Para 2026-T2 y T3 recupera los dos campos de texto de SDEM del DBF oficial;
#' para ello descarga el DBF aun si el CSV esta en cache y comprueba las llaves.
#'
#' @seealso \code{\link{fusion_enoe}}, \code{\link{descarga_enoe}}, \code{\link{procesar_vars_sociodemo}}
#'
#' @examples
#' \dontrun{
#' # Cargar datos al entorno global para el segundo trimestre de 2023
#' carga_enoe(2023, 2)
#'
#' # Cargar datos como lista sin etiquetas
#' datos <- carga_enoe(2022, 4, list = TRUE, rapida = TRUE)
#'
#' # Cargar el trimestre 2022T1 combinando ambos componentes oficiales de HOG
#' carga_enoe(2022, 1)
#' }
#'
#' @export
#' @family descarga_documenta_enoe

carga_enoe <- function(anio, trimestre, list = FALSE, rapida = FALSE,
                       intentos = 3, timeout_sec = 300, verificar_url = TRUE,
                       cache = TRUE, prefijo = NULL) {

  .validar_periodo_enoe(anio, trimestre)
  .validar_opciones_descarga(intentos, timeout_sec, verificar_url, cache)

  # 2. Determinar prefijo si no se indico
  if (is.null(prefijo)) {
    prefijo <- if ((anio == 2020 && trimestre >= 3) || (anio %in% 2021:2022)) "enoen" else "enoe"
  }

  # 3. Configurar carpetas y tablas
  tablas <- c("viv", "hog", "sdem", "coe1", "coe2")
  url_info <- .construir_url_enoe(anio, trimestre)
  unzip_dir <- paste0("zip/enoe_", anio, "_", trimestre, "t")
  dir.create("zip", recursive = TRUE, showWarnings = FALSE)
  dir.create(unzip_dir, recursive = TRUE, showWarnings = FALSE)

  usar_cache <- cache && .verificar_cache(unzip_dir, tablas, url_info$prefijo, anio, trimestre)

  if (usar_cache) {
    message("Usando datos en cach\u00E9 de ", unzip_dir)
  } else {
    if (!.descargar_zip_enoe(url_info$url, url_info$zip_file, intentos, timeout_sec, verificar_url)) {
      stop("No se pudo descargar el archivo ZIP despu\u00E9s de ", intentos, " intentos.")
    }
    .preparar_extraccion_enoe(url_info$zip_file, unzip_dir, tablas, url_info$prefijo, anio, trimestre)
  }

  # 5. Cargar y procesar las tablas
  datos_lista <- lapply(tablas, function(tabla) {
    datos <- .leer_datos_enoe(tabla, unzip_dir, url_info$prefijo, anio, trimestre)
    datos <- .recuperar_sdem_si_corresponde(
      datos, tabla, anio, trimestre, intentos, timeout_sec
    )
    if (!is.null(datos) && ncol(datos) > 0) {
      datos <- .estandarizar_ids(datos, anio, trimestre)
      if (!rapida) {
        datos <- .procesar_etiquetas_enoe(datos, tabla, anio, trimestre, unzip_dir, url_info$prefijo)
      }
    }
    datos
  }) |> stats::setNames(tablas)

  # El trimestre solo se considera cargado si estan las cinco tablas.
  validas <- vapply(datos_lista, function(x) !is.null(x) && nrow(x) > 0L && ncol(x) > 0L, logical(1))
  if (!all(validas)) {
    stop('No se pudieron cargar las tablas: ', paste(tablas[!validas], collapse = ', '), call. = FALSE)
  }

  # 7. Retornar
  if (list) {
    return(datos_lista)
  } else {
    nombres_objetos <- paste0(names(datos_lista), anio, "_t", trimestre)
    list2env(stats::setNames(datos_lista, nombres_objetos), envir = .GlobalEnv)
    invisible(NULL)
  }
}
