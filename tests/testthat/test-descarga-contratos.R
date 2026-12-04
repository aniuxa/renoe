test_that('la disponibilidad central bloquea periodos no validados', {
  expect_true(.validar_periodo_enoe(2005, 1))
  expect_true(.validar_periodo_enoe(2026, 2))
  expect_true(.validar_periodo_enoe(2026, 3))
  for (periodo in list(c(2026, 4), c(2027, 1))) {
    expect_error(.construir_url_enoe(periodo[1], periodo[2]), 'ultimo validado es 2026-T3')
    expect_error(descarga_enoe(periodo[1], periodo[2]), 'ultimo validado es 2026-T3')
    expect_error(carga_enoe(periodo[1], periodo[2]), 'ultimo validado es 2026-T3')
    expect_warning(expect_null(info_trimestre(periodo[1], periodo[2])), 'periodo no habilitado')
  }
  expect_error(.validar_periodo_enoe(2020, 2), 'No existe 2020-T2')
  for (x in list(NA_real_, Inf, 2026.5, '2026', c(2025, 2026))) {
    expect_error(.validar_periodo_enoe(x, 1), 'escalares enteros')
  }
})

test_that('la descarga rechaza formatos y opciones invalidas antes de actuar', {
  expect_error(descarga_enoe(2026, 1, formato='invalido'), 'arg')
  for (x in list(0, -1, 1.5, NA_real_, Inf, c(1, 2))) {
    expect_error(descarga_enoe(2026, 1, intentos=x), 'intentos')
  }
  expect_error(carga_enoe(2026, 1, timeout_sec=0), 'timeout_sec')
  expect_error(carga_enoe(2026, 1, verificar_url=NA), 'verificar_url')
})

test_that('un ZIP invalido no se acepta ni se extrae', {
  invalido <- tempfile(fileext='.zip')
  writeLines(rep('contenido HTML incorrecto', 100), invalido)
  expect_false(.zip_enoe_valido(invalido))
  expect_false(.extraer_zip_enoe(invalido, tempfile()))
  expect_true(.zip_enoe_valido(testthat::test_path('fixtures','descarga_zip_valido.zip')))
})

test_that('se reintenta y restaura timeout antes de aceptar un ZIP', {
  fixture <- testthat::test_path('fixtures','descarga_zip_valido.zip')
  llamadas <- 0L
  testthat::local_mocked_bindings(download.file=function(url, destfile, ...) {
    llamadas <<- llamadas + 1L
    if (llamadas == 1L) return(1L)
    file.copy(fixture, destfile)
    0L
  }, .package='utils')
  anterior <- getOption('timeout')
  destino <- tempfile(fileext='.zip')
  expect_true(.descargar_zip_enoe('https://ejemplo.test/a.zip', destino, intentos=2, timeout=15))
  expect_identical(llamadas, 2L)
  expect_true(.zip_enoe_valido(destino))
  expect_identical(getOption('timeout'), anterior)
})

test_that('la descarga rechaza HTML y conserva un archivo previo en fallos', {
  llamadas <- 0L
  testthat::local_mocked_bindings(download.file=function(url, destfile, ...) {
    llamadas <<- llamadas + 1L
    writeLines(rep('respuesta HTML', 100), destfile)
    0L
  }, .package='utils')
  destino <- tempfile(fileext='.zip')
  writeLines('archivo anterior', destino)
  expect_warning(expect_false(.descargar_zip_enoe('https://ejemplo.test/a.zip', destino, intentos=2)), 'ZIP invalido')
  expect_identical(llamadas, 2L)
  expect_identical(readLines(destino), 'archivo anterior')
})

test_that('verificar_url controla la alternativa documentada de 2018-T2', {
  fixture <- testthat::test_path('fixtures','descarga_zip_valido.zip')
  urls <- character()
  testthat::local_mocked_bindings(download.file=function(url, destfile, ...) {
    urls <<- c(urls, url)
    if (length(urls) %% 2L == 1L) return(1L)
    file.copy(fixture, destfile); 0L
  }, .package='utils')
  origen <- 'https://ejemplo.test/conjunto_de_datos_enoe2018_2t_csv.zip'
  expect_true(.descargar_zip_enoe(origen, tempfile(), intentos=2, verificar_url=TRUE))
  expect_match(urls[2], 'enoe_2018_2t')
  urls <- character()
  expect_true(.descargar_zip_enoe(origen, tempfile(), intentos=2, verificar_url=FALSE))
  expect_identical(urls, rep(origen, 2))
})

test_that('la cache de archivos exige cinco tablas legibles y no vacias', {
  carpeta <- tempfile(); dir.create(carpeta)
  archivos <- file.path(carpeta, paste0(1:5,'.rds'))
  for (archivo in archivos) saveRDS(data.frame(id=1), archivo)
  expect_true(.cache_archivos_enoe_valida(archivos, 'rds'))
  writeLines('archivo corrupto', archivos[3])
  expect_false(.cache_archivos_enoe_valida(archivos, 'rds'))
  saveRDS(data.frame(id=numeric()), archivos[3])
  expect_false(.cache_archivos_enoe_valida(archivos, 'rds'))
})

test_that('la cache CSV exige encabezado y al menos una fila', {
  carpeta <- tempfile(); dir.create(carpeta)
  tablas <- c('viv','hog','sdem','coe1','coe2')
  archivos <- file.path(carpeta, paste0('conjunto_de_datos_',tablas,'_enoe_2026_1t.csv'))
  for (archivo in archivos) writeLines(c('id','1'), archivo)
  expect_true(.verificar_cache(carpeta, tablas, 'enoe', 2026, 1))
  writeLines('id', archivos[3])
  expect_false(.verificar_cache(carpeta, tablas, 'enoe', 2026, 1))
})

test_that('descarga escribe cinco tablas y vuelve a usar solo cache valida', {
  carpeta <- tempfile(); dir.create(carpeta)
  anterior <- getwd(); setwd(carpeta); on.exit(setwd(anterior), add=TRUE)
  llamadas <- 0L
  testthat::local_mocked_bindings(
    .descargar_zip_enoe=function(...) { llamadas <<- llamadas + 1L; TRUE },
    .preparar_extraccion_enoe=function(...) TRUE,
    .leer_datos_enoe=function(...) data.frame(id=1:2),
    .estandarizar_ids=function(df, ...) df,
    .leer_sdem_dbf_oficial=function(...) data.frame(id=1:2),
    .recuperar_texto_sdem=function(datos, ...) datos,
    .package='renoe'
  )
  expect_true(descarga_enoe(2026, 1, formato='rds'))
  expect_identical(llamadas, 1L)
  expect_true(descarga_enoe(2026, 1, formato='rds'))
  expect_identical(llamadas, 1L)
  writeLines('cache corrupta', 'datos/sdem2026_1t.rds')
  expect_true(descarga_enoe(2026, 1, formato='rds'))
  expect_identical(llamadas, 2L)
  expect_equal(nrow(readRDS('datos/sdem2026_1t.rds')), 2L)
})

test_that('carga no acepta un trimestre con tablas incompletas', {
  carpeta <- tempfile(); dir.create(carpeta)
  anterior <- getwd(); setwd(carpeta); on.exit(setwd(anterior), add=TRUE)
  testthat::local_mocked_bindings(
    .verificar_cache=function(...) TRUE,
    .leer_datos_enoe=function(tabla, ...) if (tabla == 'coe2') NULL else data.frame(id=1),
    .estandarizar_ids=function(df, ...) df,
    .leer_sdem_dbf_oficial=function(...) data.frame(id=1:2),
    .recuperar_texto_sdem=function(datos, ...) datos,
    .package='renoe'
  )
  expect_error(carga_enoe(2026, 1, list=TRUE, rapida=TRUE), 'coe2')
})

test_that('una descarga incompleta no reutiliza ni sustituye CSV anteriores', {
  fixture <- normalizePath(testthat::test_path('fixtures','descarga_zip_valido.zip'), winslash='/', mustWork=TRUE)
  carpeta <- tempfile(); dir.create(carpeta)
  anterior <- getwd(); setwd(carpeta); on.exit(setwd(anterior), add=TRUE)
  dir.create('zip'); dir.create('zip/enoe_2026_1t')
  tablas <- c('viv','hog','sdem','coe1','coe2')
  archivos <- file.path('zip/enoe_2026_1t',paste0('conjunto_de_datos_',tablas,'_enoe_2026_1t.csv'))
  for (archivo in archivos) writeLines(c('id','1'),archivo)
  testthat::local_mocked_bindings(
    .descargar_zip_enoe=function(url,destfile,...) file.copy(fixture,destfile,overwrite=TRUE),
    .package='renoe'
  )
  expect_error(descarga_enoe(2026,1,formato='rds',cache=FALSE), 'cinco tablas')
  expect_true(all(file.exists(archivos)))
  expect_identical(readLines(archivos[1]), c('id','1'))
  expect_false(any(file.exists(file.path('datos',paste0(tablas,'2026_1t.rds')))))
})

test_that('una descarga completa sustituye la cache antigua por la nueva', {
  fixture <- normalizePath(testthat::test_path('fixtures','descarga_zip_completo.zip'), winslash='/', mustWork=TRUE)
  carpeta <- tempfile(); dir.create(carpeta)
  anterior <- getwd(); setwd(carpeta); on.exit(setwd(anterior), add=TRUE)
  dir.create('zip'); dir.create('zip/enoe_2026_1t')
  writeLines('antiguo', 'zip/enoe_2026_1t/antiguo.txt')
  tablas <- c('viv','hog','sdem','coe1','coe2')
  expect_true(.preparar_extraccion_enoe(fixture, 'zip/enoe_2026_1t', tablas, 'enoe', 2026, 1))
  expect_true(.verificar_cache('zip/enoe_2026_1t', tablas, 'enoe', 2026, 1))
  expect_false(file.exists('zip/enoe_2026_1t/antiguo.txt'))
  expect_length(list.files('zip', all.files=TRUE, pattern='^[.]renoe_'), 0L)
})

test_that("el lector intermedio de SDEM conserva los bytes hasta recuperar el DBF", {
  carpeta <- tempfile("codificacion_")
  dir.create(carpeta)
  latin <- file.path(carpeta, "conjunto_de_datos_sdem_ejemplo.csv")
  writeBin(c(charToRaw("texto\nNI"), as.raw(0xD1), charToRaw("O\n")), latin)
  for (trim in c(2, 3)) {
    datos <- .leer_datos_enoe("sdem", carpeta, "enoe", 2026, trim)
    expect_identical(charToRaw(iconv(datos$texto, from = "UTF-8", to = "latin1")),
                     c(charToRaw("NI"), as.raw(0xD1), charToRaw("O")))
  }
  utf8 <- file.path(carpeta, "conjunto_de_datos_hog_ejemplo.csv")
  writeBin(charToRaw("texto\nNI\u00D1O\n"), utf8)
  datos <- .leer_datos_enoe("hog", carpeta, "enoe", 2026, 3)
  expect_identical(datos$texto, "NI\u00D1O")
})

test_that("la cache previa de SDEM se actualiza y la nueva detecta modificaciones", {
  carpeta <- tempfile(); dir.create(carpeta)
  anterior <- getwd(); setwd(carpeta); on.exit(setwd(anterior), add=TRUE)
  dir.create("datos")
  archivos <- file.path("datos", paste0(c("viv","hog","sdem","coe1","coe2"), "2026_3t.rds"))
  for (archivo in archivos) saveRDS(data.frame(id=1), archivo)
  marca <- file.path("datos", ".renoe_sdem_2026_3t_rds.txt")
  writeLines(c("bytes-latin1-sin-validar-v1", unname(tools::md5sum(archivos[3]))), marca)
  llamadas <- 0L
  testthat::local_mocked_bindings(
    .descargar_zip_enoe=function(...) { llamadas <<- llamadas + 1L; TRUE },
    .preparar_extraccion_enoe=function(...) TRUE,
    .leer_datos_enoe=function(...) data.frame(id=1:2),
    .estandarizar_ids=function(df, ...) df,
    .leer_sdem_dbf_oficial=function(...) data.frame(id=1:2),
    .recuperar_texto_sdem=function(datos, ...) datos,
    .package='renoe'
  )
  expect_true(descarga_enoe(2026,3,formato='rds'))
  expect_identical(llamadas,1L)
  expect_identical(readLines(marca)[1], "texto-dbf-windows1252-v2")
  expect_true(descarga_enoe(2026,3,formato='rds'))
  expect_identical(llamadas,1L)
  saveRDS(data.frame(id=3:4), archivos[3])
  expect_true(descarga_enoe(2026,3,formato='rds'))
  expect_identical(llamadas,2L)
  expect_equal(readRDS(archivos[3])$id,1:2)
})

test_that("los formatos de caché conservan reversiblemente los bytes de SDEM", {
  carpeta <- tempfile("bytes_sdem_")
  dir.create(carpeta)
  origen <- file.path(carpeta, "conjunto_de_datos_sdem_ejemplo.csv")
  bytes <- c(charToRaw("A"), as.raw(c(0xCB, 0xD0, 0xDD, 0xDF)), charToRaw("Z"))
  writeBin(c(charToRaw("texto\n"), bytes, charToRaw("\nASCII\n")), origen)
  datos <- .leer_datos_enoe("sdem", carpeta, "enoe", 2026, 3)

  comprobar <- function(resultado) {
    expect_identical(charToRaw(iconv(resultado$texto[1], "UTF-8", "latin1")), bytes)
    expect_identical(resultado$texto[2], "ASCII")
  }
  rds <- file.path(carpeta, "sdem.rds")
  dta <- file.path(carpeta, "sdem.dta")
  parquet <- file.path(carpeta, "sdem.parquet")
  saveRDS(datos, rds)
  haven::write_dta(datos, dta)
  arrow::write_parquet(datos, parquet, compression = "snappy")
  comprobar(readRDS(rds))
  comprobar(haven::read_dta(dta))
  comprobar(arrow::read_parquet(parquet))
})

test_that("la recuperación de SDEM usa llaves y conserva el resto de la tabla", {
  datos <- data.frame(cve_ent = c(1, 1), con = c(1, 2), upm = 1,
    n_pro_viv = 1, v_sel = 1, n_hog = 1, h_mud = 0, n_ent = 1,
    per = 326, n_ren = 1, cs_p21_des = c("-", "+"),
    cs_p23_des = c("A", NA), otra = c(9, 7))
  dbf <- datos[2:1, ]
  dbf$cs_p21_des <- c(rawToChar(as.raw(0xc9)), rawToChar(as.raw(0xc1)))
  dbf$cs_p23_des <- c(NA_character_, rawToChar(as.raw(0xd1)))
  salida <- .recuperar_texto_sdem(datos, dbf, 2026, 3)
  expect_identical(salida$cs_p21_des, c("\u00c1", "\u00c9"))
  expect_identical(salida$cs_p23_des, c("\u00d1", NA_character_))
  expect_identical(salida$otra, datos$otra)
  expect_identical(salida$con, datos$con)
  carpeta <- tempfile("formatos_texto_"); dir.create(carpeta)
  rds <- file.path(carpeta, "sdem.rds")
  dta <- file.path(carpeta, "sdem.dta")
  parquet <- file.path(carpeta, "sdem.parquet")
  saveRDS(salida, rds)
  haven::write_dta(salida, dta)
  arrow::write_parquet(salida, parquet)
  for (leido in list(readRDS(rds), haven::read_dta(dta), arrow::read_parquet(parquet))) {
    # Stata representa los valores de texto faltantes como cadenas vacias.
    for (campo in c("cs_p21_des", "cs_p23_des")) {
      texto <- as.character(leido[[campo]])
      texto[!is.na(texto) & texto == ""] <- NA_character_
      expect_identical(texto, salida[[campo]])
    }
  }

  duplicado <- dbf; duplicado[2, ] <- duplicado[1, ]
  expect_error(.recuperar_texto_sdem(datos, duplicado, 2026, 3), "duplicados")
  expect_error(.recuperar_texto_sdem(datos, dbf[-1, ], 2026, 3), "no coinciden")
  dbf$per <- 226
  expect_error(.recuperar_texto_sdem(datos, dbf, 2026, 3), "periodo")
  dbf$per <- 326; dbf$con[1] <- NA
  expect_error(.recuperar_texto_sdem(datos, dbf, 2026, 3), "faltantes o invalidos")
  expect_error(.recuperar_texto_sdem(datos, dbf[, -1], 2026, 3), "campos esperados")
})

test_that("un DBF no disponible no sustituye la cache existente", {
  carpeta <- tempfile(); dir.create(carpeta)
  anterior <- getwd(); setwd(carpeta); on.exit(setwd(anterior), add = TRUE)
  dir.create("datos")
  archivos <- file.path("datos", paste0(c("viv", "hog", "sdem", "coe1", "coe2"), "2026_3t.rds"))
  for (archivo in archivos) saveRDS(data.frame(id = 7), archivo)
  huellas <- tools::md5sum(archivos)
  testthat::local_mocked_bindings(
    .descargar_zip_enoe = function(...) TRUE,
    .preparar_extraccion_enoe = function(...) TRUE,
    .leer_datos_enoe = function(...) data.frame(id = 1),
    .estandarizar_ids = function(df, ...) df,
    .leer_sdem_dbf_oficial = function(...) stop("DBF no disponible"),
    .package = "renoe"
  )
  avisos <- character()
  resultado <- withCallingHandlers(descarga_enoe(2026, 3, formato = "rds", cache = FALSE),
    warning = function(w) { avisos <<- c(avisos, conditionMessage(w)); invokeRestart("muffleWarning") })
  expect_false(resultado)
  expect_true(any(grepl("Error procesando tabla sdem", avisos)))
  expect_identical(tools::md5sum(archivos), huellas)
  expect_false(file.exists(file.path("datos", ".renoe_sdem_2026_3t_rds.txt")))
})

test_that("carga y fusión recuperan SDEM con y sin caché CSV", {
  carpeta <- tempfile(); dir.create(carpeta)
  anterior <- getwd(); setwd(carpeta); on.exit(setwd(anterior), add = TRUE)
  cache_disponible <- TRUE
  lecturas_dbf <- list()
  testthat::local_mocked_bindings(
    .verificar_cache = function(...) cache_disponible,
    .descargar_zip_enoe = function(...) TRUE,
    .preparar_extraccion_enoe = function(...) TRUE,
    .leer_datos_enoe = function(tabla, ...) {
      if (tabla == "sdem") data.frame(id = 1, r_def = 0, c_res = 1, cs_p21_des = "-", cs_p23_des = "+")
      else if (tabla == "coe1") data.frame(id = 1, p1 = 1)
      else data.frame(id = 1)
    },
    .leer_sdem_dbf_oficial = function(anio, trimestre, intentos, timeout_sec) {
      lecturas_dbf[[length(lecturas_dbf) + 1L]] <<- c(anio, trimestre, intentos, timeout_sec)
      data.frame(id = 1)
    },
    .recuperar_texto_sdem = function(datos, dbf, ...) {
      datos$cs_p21_des <- "\u00c1"; datos$cs_p23_des <- "\u00c9"; datos
    },
    .estandarizar_ids = function(df, ...) df,
    .procesar_etiquetas_enoe = function(df, ...) df,
    .llaves_union_enoe = function(...) list(idviv = "id", idhog = "id", idsdem = "id"),
    .package = "renoe"
  )
  for (trimestre in 2:3) {
    for (rapida in c(TRUE, FALSE)) {
      cargados <- carga_enoe(2026, trimestre, list = TRUE, rapida = rapida,
                             intentos = 2, timeout_sec = 17)
      expect_identical(cargados$sdem$cs_p21_des, "\u00c1")
      expect_identical(cargados$sdem$cs_p23_des, "\u00c9")
    }
    for (cache_disponible in c(TRUE, FALSE)) {
      fusion <- fusion_enoe(2026, trimestre, rapida = TRUE, intentos = 2, timeout_sec = 17)
      expect_identical(fusion$cs_p21_des, "\u00c1")
      expect_identical(fusion$cs_p23_des, "\u00c9")
    }
    cache_disponible <- TRUE
  }
  expect_length(lecturas_dbf, 8L)
  for (lectura in lecturas_dbf) expect_equal(unname(lectura[3:4]), c(2, 17))
})

test_that("carga y fusión no entregan SDEM si falla la recuperación", {
  carpeta <- tempfile(); dir.create(carpeta)
  anterior <- getwd(); setwd(carpeta); on.exit(setwd(anterior), add = TRUE)
  testthat::local_mocked_bindings(
    .verificar_cache = function(...) TRUE,
    .leer_datos_enoe = function(tabla, ...) data.frame(id = 1),
    .estandarizar_ids = function(df, ...) df,
    .leer_sdem_dbf_oficial = function(...) stop("DBF no disponible"),
    .package = "renoe"
  )
  expect_error(carga_enoe(2026, 3, list = TRUE, rapida = TRUE), "DBF no disponible")
  expect_error(fusion_enoe(2026, 3, rapida = TRUE), "DBF no disponible")
})
