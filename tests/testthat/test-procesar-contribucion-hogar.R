datos_contribucion <- function() {
  data.frame(
    anio = 2021L, trim = "t1",
    folio2 = c("a", "b", "b", "b"),
    ingocup_imp = c(100, 300, NA, NA),
    ipc = 100, hrsocup = c(40, 40, NA, NA),
    t_trabajo_hogar_armonizado = c(10, 20, 10, 0),
    t_total_instrumento = c(12, 22, 12, 2),
    tam_hog = c(1, 3, 3, 3), fac = c(10, 20, 20, 20), relative = 1L
  )
}

test_that("agregados y quintiles de hogar son constantes dentro del hogar", {
  y <- procesar_contribucion_hogar(datos_contribucion())
  expect_equal(unique(y$ing_hog[y$folio2 == "b"]), 300)
  expect_equal(unique(y$norem_hog_armonizado[y$folio2 == "b"]), 30)
  expect_length(unique(y$quintil_ing_hog_pc[y$folio2 == "b"]), 1L)
  expect_length(unique(y$quintil_norem_pc_armonizado[y$folio2 == "b"]), 1L)
})

test_that("el servicio domestico no aporta ni recibe indicadores del hogar empleador", {
  x <- datos_contribucion()
  servicio <- x[1, ]
  servicio$relative <- 7L
  servicio$ingocup_imp <- 500
  servicio$t_trabajo_hogar_armonizado <- 40
  servicio$t_total_instrumento <- 50
  referencia <- procesar_contribucion_hogar(x)
  x <- rbind(x, servicio)
  y <- procesar_contribucion_hogar(x)
  expect_equal(y$ing_hog[1], 100)
  expect_equal(y$ing_hog_pc_sego[1], 0)
  expect_equal(y$norem_hog_armonizado[1], 10)
  expect_equal(y$norem_hog_instrumento[1], 12)
  for (variable in c("quintil_ing_hog_pc", "quintil_ing_hog_pc_sego",
                     "quintil_norem_pc_armonizado")) {
    expect_equal(as.numeric(y[[variable]][seq_len(nrow(referencia))]),
                 as.numeric(referencia[[variable]]), info = variable)
  }
  expect_true(all(is.na(y[nrow(y), c("ing_hog", "ing_hog_pc", "ing_hog_pc_sego",
    "norem_hog_armonizado", "norem_hog_instrumento", "norem_pc_armonizado",
    "quintil_ing_hog_pc", "quintil_ing_hog_pc_sego", "quintil_norem_pc_armonizado")])))
})

test_that("la pertenencia faltante no se interpreta como integrante", {
  x <- datos_contribucion()
  x$relative[1] <- NA_integer_
  expect_error(procesar_contribucion_hogar(x), "relative.*faltantes")
  x$relative <- NULL
  expect_error(procesar_contribucion_hogar(x), "relative")
})

test_that("un registro sin integrantes identificados no recibe indicadores del hogar", {
  x <- datos_contribucion()[1, , drop = FALSE]
  x$relative <- 7L
  y <- procesar_contribucion_hogar(x)
  expect_true(is.na(y$ing_hog))
  expect_true(is.na(y$quintil_ing_hog_pc))
  expect_true(is.na(y$quintil_ing_hog_pc_sego))
  expect_true(is.na(y$norem_hog_armonizado))
})

test_that("los faltantes del servicio no contaminan los agregados del hogar", {
  x <- datos_contribucion()
  servicio <- x[1, ]
  servicio$relative <- 7L
  servicio$ingocup_imp <- NA_real_
  servicio$t_trabajo_hogar_armonizado <- NA_real_
  servicio$t_total_instrumento <- NA_real_
  y <- procesar_contribucion_hogar(rbind(x, servicio))
  expect_equal(y$ing_hog[1], 100)
  expect_equal(y$norem_hog_armonizado[1], 10)
  expect_equal(y$norem_hog_instrumento[1], 12)
})

test_that("un hogar sin valores observados conserva NA", {
  x <- datos_contribucion()
  x$ingocup_imp[x$folio2 == "b"] <- NA_real_
  x$t_trabajo_hogar_armonizado[x$folio2 == "b"] <- NA_real_
  x$t_total_instrumento[x$folio2 == "b"] <- NA_real_
  y <- procesar_contribucion_hogar(x)
  expect_true(all(is.na(y$ing_hog[y$folio2 == "b"])))
  expect_true(all(is.na(y$norem_hog_armonizado[y$folio2 == "b"])))
  expect_true(all(is.na(y$norem_hog_instrumento[y$folio2 == "b"])))
})

test_that("el factor debe ser constante dentro del hogar", {
  x <- datos_contribucion()
  x$fac[3] <- 99
  expect_error(procesar_contribucion_hogar(x), "constante")
})
