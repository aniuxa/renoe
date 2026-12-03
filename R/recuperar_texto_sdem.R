# Recupera los campos abiertos del DBF oficial cuando el CSV presenta daños.
.recuperar_texto_sdem <- function(datos, dbf, anio, trimestre) {
  claves <- c("cve_ent", "con", "upm", "n_pro_viv", "v_sel", "n_hog",
              "h_mud", "n_ent", "per", "n_ren")
  campos <- c("cs_p21_des", "cs_p23_des")
  requeridas <- c(claves, campos)
  names(dbf) <- tolower(names(dbf))
  if (anyDuplicated(names(dbf)) || anyDuplicated(names(datos)) ||
      !all(requeridas %in% names(datos)) || !all(requeridas %in% names(dbf))) {
    stop("SDEM CSV y DBF deben contener todas las llaves y campos esperados.", call. = FALSE)
  }
  normalizar <- function(tabla) {
    partes <- lapply(tabla[claves], function(x) {
      x <- trimws(as.character(x))
      if (anyNA(x) || any(!grepl("^[0-9]+$", x))) {
        stop("Las llaves de SDEM contienen valores faltantes o invalidos.", call. = FALSE)
      }
      sub("^0+(?=[0-9])", "", x, perl = TRUE)
    })
    do.call(paste, c(partes, sep = "|"))
  }
  periodo <- paste0(trimestre, sprintf("%02d", anio %% 100L))
  if (anyNA(datos$per) || anyNA(dbf$per) ||
      any(as.character(datos$per) != periodo) || any(as.character(dbf$per) != periodo)) {
    stop("El periodo de SDEM CSV o DBF no coincide con el trimestre solicitado.", call. = FALSE)
  }
  llave_csv <- normalizar(datos)
  llave_dbf <- normalizar(dbf)
  if (anyDuplicated(llave_csv) || anyDuplicated(llave_dbf)) {
    stop("Las llaves de SDEM CSV o DBF contienen duplicados.", call. = FALSE)
  }
  indice <- match(llave_csv, llave_dbf)
  if (length(llave_csv) != length(llave_dbf) || anyNA(indice)) {
    stop("Las llaves de SDEM CSV y DBF no coinciden completamente.", call. = FALSE)
  }
  for (campo in campos) {
    texto <- as.character(dbf[[campo]])
    convertido <- iconv(texto, from = "windows-1252", to = "UTF-8", sub = NA)
    if (any(!is.na(texto) & is.na(convertido))) {
      stop("No se pudo convertir el texto de SDEM DBF a UTF-8.", call. = FALSE)
    }
    datos[[campo]] <- convertido[indice]
  }
  datos
}

.leer_sdem_dbf_oficial <- function(anio, trimestre, intentos, timeout_sec) {
  nombre <- sprintf("ENOE_SDEMT%d%02d.dbf", trimestre, anio %% 100L)
  url <- sprintf(paste0("https://www.inegi.org.mx/contenidos/programas/enoe/15ymas/",
                        "microdatos/enoe_%d_trim%d_dbf.zip"), anio, trimestre)
  temporal <- tempfile("renoe_sdem_dbf_")
  dir.create(temporal)
  on.exit(unlink(temporal, recursive = TRUE), add = TRUE)
  zip <- file.path(temporal, "sdem.zip")
  if (!.descargar_zip_enoe(url, zip, intentos, timeout_sec, FALSE)) {
    stop("No se pudo descargar el DBF oficial de SDEM.", call. = FALSE)
  }
  lista <- utils::unzip(zip, list = TRUE)$Name
  if (sum(lista == nombre) != 1L) {
    stop("El ZIP DBF no contiene exactamente el archivo SDEM del trimestre solicitado.", call. = FALSE)
  }
  utils::unzip(zip, files = nombre, exdir = temporal)
  archivo <- file.path(temporal, nombre)
  con <- file(archivo, "rb")
  marca <- tryCatch({ seek(con, 29L); readBin(con, "raw", n = 1L) },
                    finally = close(con))
  if (!identical(marca, as.raw(3L))) {
    stop("La codificacion declarada del DBF SDEM no es la esperada (Windows-1252).", call. = FALSE)
  }
  foreign::read.dbf(archivo, as.is = TRUE)
}
# Aplica la recuperacion antes de normalizar las llaves del CSV.
.recuperar_sdem_si_corresponde <- function(datos, tabla, anio, trimestre,
                                            intentos, timeout_sec) {
  if (!identical(tabla, "sdem") || anio != 2026L || !trimestre %in% c(2L, 3L)) {
    return(datos)
  }
  if (is.null(datos) || !is.data.frame(datos) || nrow(datos) == 0L) {
    stop("No se pudo leer SDEM antes de recuperar su texto.", call. = FALSE)
  }
  dbf <- .leer_sdem_dbf_oficial(anio, trimestre, intentos, timeout_sec)
  .recuperar_texto_sdem(datos, dbf, anio, trimestre)
}
