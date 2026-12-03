test_that("info_trimestre incorpora los trimestres publicados de 2026", {
  t1 <- info_trimestre(2026, 1)
  t2 <- info_trimestre(2026, 2)
  t3 <- info_trimestre(2026, 3)

  expect_equal(t1$trimestre, "t126")
  expect_equal(t1$coe_tipo, "ampliado")
  expect_equal(t1$coe_v, "v6a")
  expect_equal(t1$sdem_v, "v5a")
  expect_equal(t1$fd, "v5")
  expect_equal(t1$encoding, "UTF-8")

  expect_equal(t2$trimestre, "t226")
  expect_equal(t2$coe_tipo, "basico")
  expect_equal(t2$coe_v, "v7")
  expect_equal(t2$sdem_v, "v5a")
  expect_equal(t2$fd, "v5")
  expect_equal(t2$encoding, "mixta")
  expect_equal(t3$trimestre, "t326")
  expect_equal(t3$coe_tipo, "basico")
  expect_equal(t3$sdem_v, "v5a")
  expect_equal(t3$coe_v, "v7")
  expect_equal(t3$fd, "v5")
  expect_equal(t3$encoding, "mixta")
})

test_that("info_trimestre no habilita trimestres de 2026 aún no publicados", {
  expect_warning(
    resultado <- info_trimestre(2026, 4),
    "t426"
  )
  expect_null(resultado)
})


test_that("los documentos confirmados de 2026-T3 se identifican sin red", {
  destino <- tempfile("cuestionarios_")
  carpeta <- file.path(destino, "docs_2026_3")
  dir.create(carpeta, recursive = TRUE)
  archivos <- file.path(carpeta, c("c_bas_v7.pdf", "c_sdem_v5a.pdf", "enoe_325_fd_c_bas_amp.pdf"))
  for (archivo in archivos) writeLines("archivo de prueba", archivo)
  rutas <- descargar_cuestionarios(2026, 3, destino = destino)
  expect_setequal(unname(rutas), archivos)
})

test_that("las versiones pendientes siguen generando una advertencia", {
  destino <- tempfile("cuestionarios_")
  carpeta <- file.path(destino, "docs_2026_3")
  dir.create(carpeta, recursive = TRUE)
  archivo <- file.path(carpeta, "c_sdem_v5a.pdf")
  writeLines("archivo de prueba", archivo)
  testthat::local_mocked_bindings(
    info_trimestre = function(...) data.frame(coe_tipo = "basico", coe_v = NA_character_,
                                              sdem_v = "v5a", fd = NA_character_),
    .package = "renoe"
  )
  expect_warning(rutas <- descargar_cuestionarios(2026, 3, destino = destino),
                 "Versiones documentales no confirmadas.*coe_v, fd")
  expect_identical(unname(rutas), archivo)
})
