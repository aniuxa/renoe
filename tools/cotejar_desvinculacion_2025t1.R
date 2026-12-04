# Cotejo por persona-panel con el recálculo guardado de Desvinculación.
# Argumentos: transversal parquet, carpeta work_aging_retirement_v3.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
suppressPackageStartupMessages({library(dplyr); library(arrow); library(readr)})
pkgload::load_all('.', quiet=TRUE)
raiz <- args[[2]]
risk <- readRDS(file.path(raiz, 'data-derived', 'risk_set_50plus_t1.rds')) |>
  mutate(risk_row = row_number()) |> filter(lca_estimation_sample) |>
  select(risk_row, panel, id_seq_panel)
inv <- read_csv(file.path(raiz,'results','published_panels_inventory.csv'),show_col_types=FALSE) |>
  filter(start == '2025_1t', article_period, local_exists, bytes_match)
stopifnot(nrow(inv) == 1L)
keys <- arrow::read_parquet(inv$local_path[[1]], col_select=c('panel','id_seq_panel','onda_panel','folio3')) |>
  filter(onda_panel == 1L) |> inner_join(filter(risk, panel == inv$panel[[1]]),
    by=c('panel','id_seq_panel'))
ref <- readRDS(file.path(raiz,'auditoria_inferencia_20261127','ingresos_quintiles_corregidos_20261203.rds'))
stopifnot(!anyDuplicated(keys$risk_row), !anyDuplicated(ref$risk_row))
keys <- keys |> left_join(ref,by='risk_row')
vars <- c('folio2','folio3','relative','tam_hog','fac','ingocup_imp','ipc','hrsocup',
          't_trabajo_hogar_armonizado','t_total_instrumento')
x <- arrow::read_parquet(args[[1]],col_select=all_of(vars))
stopifnot(!anyDuplicated(x$folio3))
y <- procesar_contribucion_hogar(x) |> select(folio3,ing_hog,ing_hog_pc,
  quintil_ing_hog_pc,ing_hog_pc_sego,quintil_ing_hog_pc_sego)
z <- keys |> left_join(y,by='folio3')
stopifnot(nrow(z)==nrow(keys),nrow(z)>0)
mapa <- c(ing_hog='ing_cor',ing_hog_pc='ing_pc_cor',quintil_ing_hog_pc='quintil_pc_cor',
          ing_hog_pc_sego='ing_sego_cor',quintil_ing_hog_pc_sego='quintil_sego_cor')
for(v in names(mapa)) {
  ok <- isTRUE(all.equal(as.numeric(z[[v]]),as.numeric(z[[mapa[[v]]]]),
                         check.attributes=FALSE,tolerance=1e-8))
  cat(v,if(ok) 'COINCIDE' else 'DIFIERE','\n')
  stopifnot(ok)
}
cat('registros',nrow(z),'servicio',sum(z$relative==7),'panel',inv$panel[[1]],'\n')
