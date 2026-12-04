# Verificacion independiente de indicadores de cuidado en un trimestre completo.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
suppressPackageStartupMessages({library(dplyr); library(arrow)})
pkgload::load_all(".", quiet = TRUE)
vars <- c("anio", "trim", "folio2", "fac", "ent", "edad", "sexo", "clase2",
          "relative", "hrsocup", "t_cuidado_directo", "t_cuidado_amplio",
          "jefa_mujer", "jefe_hombre", "h_00_05", "h_06_12", "h_13_17",
          "d_00_05", "d_06_12", "d_13_17")
x <- arrow::read_parquet(args[[1]], col_select = all_of(vars))
y <- procesar_cuidado_extra(x)
sumobs <- function(v) if (!length(v)) 0 else if (all(is.na(v))) NA_real_ else sum(v, na.rm=TRUE)
ref <- x |> filter(relative != 7) |> group_by(anio, trim, folio2) |>
  summarise(n = n(), adultos = sum(!is.na(edad) & edad >= 18),
    horas = sumobs(hrsocup[!is.na(edad) & edad >= 18 & !is.na(clase2) & clase2 == 1]),
    cuidado_amplio = if (any(!is.na(edad) & edad >= 13 & edad <= 17) && !any(!is.na(edad) & edad >= 13 & edad <= 17 & !is.na(t_cuidado_amplio))) NA_real_ else sumobs(t_cuidado_amplio[!is.na(edad) & edad >= 13 & edad <= 17 & !is.na(t_cuidado_amplio) & t_cuidado_amplio > 0]),
    cuidado_directo = if (any(!is.na(edad) & edad >= 13 & edad <= 17) && !any(!is.na(edad) & edad >= 13 & edad <= 17 & !is.na(t_cuidado_directo))) NA_real_ else sumobs(t_cuidado_directo[!is.na(edad) & edad >= 13 & edad <= 17 & !is.na(t_cuidado_directo) & t_cuidado_directo > 0]),
    .groups = "drop")
z <- x |> mutate(.fila = row_number()) |> filter(relative != 7) |>
  left_join(ref, by=c("anio", "trim", "folio2"))
mapa <- c(n_personas="n", n_adultos="adultos", horas_laborales_hogar="horas",
          horas_cuidado_amplio_adolescentes="cuidado_amplio",
          horas_cuidado_directo_adolescentes="cuidado_directo")
for (v in names(mapa)) {
  ok <- isTRUE(all.equal(as.numeric(y[[v]][z$.fila]), as.numeric(z[[mapa[[v]]]]),
                         check.attributes=FALSE, tolerance=1e-8))
  cat(v, if (ok) "COINCIDE" else "DIFIERE", "\n")
  stopifnot(ok, all(is.na(y[[v]][x$relative == 7])))
}
cat("filas", nrow(x), "servicio", sum(x$relative == 7), "hogares", nrow(ref), "\n")
