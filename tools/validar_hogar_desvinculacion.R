# Comparacion independiente con la reconstruccion de Desvinculacion.
# Uso: Rscript tools/validar_hogar_desvinculacion.R ruta_trimestre.parquet
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, requireNamespace("dineq", quietly = TRUE))
suppressPackageStartupMessages({library(dplyr); library(arrow)})
pkgload::load_all(".", quiet = TRUE)
vars <- c("folio2", "relative", "tam_hog", "fac", "ingocup_imp", "ipc",
          "hrsocup", "t_trabajo_hogar_armonizado", "t_total_instrumento",
          "ing_hog", "quintil_ing_hog_pc", "quintil_ing_hog_pc_sego",
          "norem_hog_armonizado", "norem_hog_instrumento")
x <- arrow::read_parquet(args[[1]], col_select = all_of(vars))
stopifnot(!anyNA(x$relative))
anterior <- x |> select(ing_hog, quintil_ing_hog_pc, quintil_ing_hog_pc_sego,
                         norem_hog_armonizado, norem_hog_instrumento)
x <- x |> select(-all_of(names(anterior)))
resultado <- procesar_contribucion_hogar(x)
sumobs <- function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE)
miembros <- x |> filter(relative != 7) |>
  mutate(ingreso = if_else(!is.na(ipc) & ipc != 0, ingocup_imp / ipc * 100, NA_real_))
h <- miembros |> group_by(folio2) |>
  summarise(n = n(), tam = first(tam_hog), fac_hog = first(fac),
            ingreso = sumobs(ingreso), horas = sumobs(t_trabajo_hogar_armonizado),
            horas_instrumento = sumobs(t_total_instrumento), .groups = "drop") |>
  mutate(pc = if_else(tam > 0, ingreso / tam, NA_real_),
         horas_pc = if_else(tam > 0, horas / tam, NA_real_))
stopifnot(all(h$n == h$tam))
h$q <- as.numeric(dineq::ntiles.wtd(h$pc, n = 5, weights = h$fac_hog))
h$q_horas <- as.numeric(dineq::ntiles.wtd(h$horas_pc, n = 5, weights = h$fac_hog))
miembros <- miembros |> left_join(h, by = "folio2") |>
  mutate(sego = if_else(tam > 0 & !is.na(ingreso.y), (ingreso.y - ingreso.x) / tam, NA_real_))
miembros$q_sego <- as.numeric(dineq::ntiles.wtd(miembros$sego, n = 5, weights = miembros$fac))
ref <- x |> mutate(.fila = row_number()) |> filter(relative != 7) |>
  select(.fila) |> bind_cols(miembros |> select(ingreso.y, pc, q, horas, horas_instrumento, horas_pc, q_horas, sego, q_sego))
igual <- function(a, b) isTRUE(all.equal(as.numeric(a), as.numeric(b), check.attributes = FALSE, tolerance = 1e-8))
mapa <- c(ing_hog="ingreso.y", ing_hog_pc="pc", quintil_ing_hog_pc="q",
          norem_hog_armonizado="horas", norem_hog_instrumento="horas_instrumento",
          norem_pc_armonizado="horas_pc", quintil_norem_pc_armonizado="q_horas",
          ing_hog_pc_sego="sego", quintil_ing_hog_pc_sego="q_sego")
for (v in names(mapa)) {
  ok <- igual(resultado[[v]][ref$.fila], ref[[mapa[[v]]]])
  cat(v, if (ok) "COINCIDE" else "DIFIERE", "\n")
  stopifnot(ok, all(is.na(resultado[[v]][x$relative == 7])))
}
for (v in names(anterior)) {
  a <- as.numeric(anterior[[v]]); b <- as.numeric(resultado[[v]])
  cat("CAMBIO", v, sum(!is.na(a) & !is.na(b) & abs(a-b) > 1e-8),
      "nuevos_NA", sum(!is.na(a) & is.na(b)), "\n")
}
cat("filas", nrow(x), "miembros", nrow(miembros), "servicio", sum(x$relative == 7), "hogares", nrow(h), "\n")
