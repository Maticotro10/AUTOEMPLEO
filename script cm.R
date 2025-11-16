# ============================================
# ENAHO Panel 2020–2024 | Módulo 200 (Miembros)
# Wide -> Long (panel) con llaves anuales limpias
# Correcciones: normalización nombres, llaves válidas, desduplicación rápida,
# checks en data.table (sin pipes)
# ============================================

library(data.table)
library(dplyr)
library(tidyr)
library(stringr)
library(arrow)
# Rendimiento
data.table::setDTthreads(percent = 100)
options(scipen = 999) # evita notación científica al imprimir

# 0) Cargar --------------------------------------------------------------
ruta <- "C:/Users/matia/Desktop/bases de datos/Características de los miembros del Hogar (2020-2024)/Características de los Miembros del Hogar (2020-2024).csv"
miembros <- data.table::fread(ruta, encoding = "Latin-1", header = TRUE, showProgress = TRUE)
data.table::setDT(miembros)

# 1) Normalización de nombres -------------------------------------------
# - Asegura UTF-8, corrige mojibake típico de Ñ y pasa a mayúsculas.
oldn <- names(miembros)
newn <- oldn |>
  enc2utf8() |>
  (\(x) gsub("Ã‘", "Ñ", x, fixed = TRUE))() |>
  (\(x) gsub("Ã±", "Ñ", x, fixed = TRUE))() |>
  (\(x) chartr("ñÑ", "ÑÑ", x))() |>
  toupper()
data.table::setnames(miembros, old = oldn, new = newn)

# 1.1) Renombra "base" (sin sufijo) para auditoría (opcional)
if ("CONGLOME" %in% names(miembros)) data.table::setnames(miembros, "CONGLOME", "CONGLOME_BASE")
if ("VIVIENDA" %in% names(miembros)) data.table::setnames(miembros, "VIVIENDA", "VIVIENDA_BASE")

# 2) Tipos críticos ------------------------------------------------------
# p201pcor como texto para preservar 16 dígitos
if ("P201PCOR" %in% names(miembros)) miembros[, P201PCOR := as.character(P201PCOR)]

# 3) Columnas con sufijo _YY (20..24) y armonización de tipos por tronco -
vars_panel <- grep("_[0-9]{2}$", names(miembros), value = TRUE)

if (length(vars_panel) > 0) {
  stems <- str_replace(vars_panel, "_[0-9]{2}$", "")
  tipos <- vapply(miembros[, ..vars_panel], function(x) class(x)[1], character(1))
  mapa <- data.frame(col = vars_panel, stem = stems, tipo = tipos, stringsAsFactors = FALSE)
  stems_mix <- mapa %>% group_by(stem) %>% filter(dplyr::n_distinct(tipo) > 1) %>% pull(stem) %>% unique()
  if (length(stems_mix) > 0) {
    cols_to_char <- mapa$col[mapa$stem %in% stems_mix]
    miembros[, (cols_to_char) := lapply(.SD, as.character), .SDcols = cols_to_char]
  }
}

# 4) Wide -> Long --------------------------------------------------------
miembros_long <- as_tibble(miembros) %>%
  pivot_longer(
    cols = all_of(vars_panel),
    names_to = c(".value", "anio_suf"),
    names_pattern = "(.*)_([0-9]{2})$"
  ) %>%
  mutate(anio = suppressWarnings(as.integer(paste0("20", anio_suf)))) %>%
  select(-anio_suf) %>%
  # nombres en minúsculas post-pivot
  rename_with(~ tolower(.x)) %>%
  # estandariza nombre del año si vino como año/aÑo
  { if ("año" %in% names(.)) rename(., anio_cal = "año") else . } %>%
  { if ("aÑo" %in% names(.)) rename(., anio_cal = "aÑo") else . } %>%
  # reconstrucción de identificadores anuales
  mutate(
    conglome = dplyr::coalesce(conglome, nconglome),     # usa nconglome si existe y conglome es NA
    # <<< MOD: NO coalescear numpanh con hogar (enlace panel ≠ secuencial anual)
    # numpanh = dplyr::coalesce(numpanh, hogar),         # <-- eliminado
    p201pcor = as.character(p201pcor)
  )

# 4.1) Filtra filas sin información efectiva y exige llaves anuales ------
# (clave anual operativa mínima: conglome + vivienda + hogar + codperso)
llaves_basicas <- c("anio","p201pcor","conglome","vivienda","hogar","codperso","numpanh")
miembros_long <- miembros_long %>%
  filter(if_any(everything(), ~ !is.na(.))) %>%
  filter(!is.na(conglome) & !is.na(vivienda) & !is.na(hogar) & !is.na(codperso))
# <<< MOD: NO exigir numpanh aquí; lo validamos con assert más abajo
# (así no descartamos filas útiles para detectar huecos en numpanh)

# 5) Desduplicación persona–año (rápida, data.table) ---------------------
data.table::setDT(miembros_long)
# 5.0) elimina duplicados idénticos
miembros_long <- unique(miembros_long)
# 5.1) claves con más de una fila
dups_keys <- miembros_long[, .N, by = .(p201pcor, anio)][N > 1, .(p201pcor, anio)]
# 5.2) separa no duplicados y duplicados
no_dup <- miembros_long[!dups_keys, on = .(p201pcor, anio)]
dup_blk <- miembros_long[ dups_keys, on = .(p201pcor, anio)]
# 5.3) calcula score solo en duplicados (nº de no-NA, excluye llaves)
if (nrow(dup_blk) > 0) {
  cols_score <- setdiff(names(dup_blk), c("p201pcor","anio"))
  dup_blk[, score__ := rowSums(!is.na(.SD)), .SDcols = cols_score]
  best_dup <- dup_blk[ , .SD[which.max(score__)], by = .(p201pcor, anio)][, score__ := NULL]
  miembros_long <- data.table::rbindlist(list(no_dup, best_dup), use.names = TRUE)
} else {
  miembros_long <- no_dup
}

# 6) (Opcional) Banderas de consistencia con *_BASE ----------------------
if ("CONGLOME_BASE" %in% names(miembros)) {
  if (!"conglome_base" %in% names(miembros_long) && "CONGLOME_BASE" %in% names(miembros)) {
    miembros_long[, conglome_base := miembros$CONGLOME_BASE[1L] ]
  }
}
if ("VIVIENDA_BASE" %in% names(miembros)) {
  if (!"vivienda_base" %in% names(miembros_long) && "VIVIENDA_BASE" %in% names(miembros)) {
    miembros_long[, vivienda_base := miembros$VIVIENDA_BASE[1L] ]
  }
}
if ("conglome_base" %in% names(miembros_long)) {
  miembros_long[, flag_conglome_base := fifelse(!is.na(conglome_base) & conglome_base != conglome, 1L, 0L)]
}
if ("vivienda_base" %in% names(miembros_long)) {
  miembros_long[, flag_vivienda_base := fifelse(!is.na(vivienda_base) & vivienda_base != vivienda, 1L, 0L)]
}

# 7) Checks (SIN pipes, estilo data.table) --------------------------------
# Asegura nombre 'anio'
if ("año" %in% names(miembros_long)) data.table::setnames(miembros_long, "año", "anio")
if ("aÑo" %in% names(miembros_long)) data.table::setnames(miembros_long, "aÑo", "anio")

cat("Dimensiones long:\n"); print(dim(miembros_long))

cat("\nNA en llaves:\n")
print(
  miembros_long[ , .(
    na_p201pcor = sum(is.na(p201pcor)),
    na_anio     = sum(is.na(anio)),
    na_numpanh  = sum(is.na(numpanh)),
    na_conglome = sum(is.na(conglome)),
    na_vivienda = sum(is.na(vivienda))
  )]
)

cat("\nDuplicados persona–año (debería estar vacío):\n")
print( miembros_long[ , .N, by = .(p201pcor, anio)][N > 1][order(-N)] )

cat("\nTamaño de hogar por año (top 20):\n")
print( miembros_long[ , .N, by = .(numpanh, anio)][order(anio, -N)][1:20] )

cat("\nConteos básicos por año:\n")
print(
  miembros_long[ , .(
    personas       = uniqueN(p201pcor),
    # <<< MOD: hogares de panel por NUMPANH (no por HOGAR)
    hogares_panel  = uniqueN(paste(anio, conglome, vivienda, numpanh, sep = "-")),
    # (opcional) hogares operativos anuales:
    hogares_oper   = uniqueN(paste(anio, conglome, vivienda, hogar,   sep = "-")),
    registros      = .N
  ), by = anio][order(anio)]
)

# 7.1) Resumen tamaño de hogar anual (evita integer/double mix)
hhsize <- miembros_long[, .N, by = .(anio, conglome, vivienda, hogar)][, N := as.numeric(N)]
hhsize_res <- hhsize[
  , .(
    p1  = quantile(N, 0.01, type = 7, na.rm = TRUE),
    p5  = quantile(N, 0.05, type = 7, na.rm = TRUE),
    p50 = median(N, na.rm = TRUE),
    p95 = quantile(N, 0.95, type = 7, na.rm = TRUE),
    p99 = quantile(N, 0.99, type = 7, na.rm = TRUE),
    max = max(N, na.rm = TRUE)
  ),
  by = anio
][order(anio)]
print(hhsize_res)

# 7.2) IDs canónicos (persona y hogar panel)
miembros_long[, hogar_id_panel := paste(anio, conglome, vivienda, numpanh, sep = "-")]  # <<< MOD
miembros_long[, persona_id     := paste(anio, p201pcor, sep = "-")]

# 7.3) Asserts fuertes (fallan si no se cumple)
stopifnot(miembros_long[, .N, by = .(p201pcor, anio)][, all(N == 1)])                  # persona–año único
# <<< MOD: exigir numpanh presente (enlace panel)
stopifnot(sum(is.na(miembros_long$numpanh)) == 0)                                       # numpanh sin NA
# cardinalidad hogar–año >= 1 (trivial, pero deja registro)
miembros_long[, .N, by = .(numpanh, anio)][, stopifnot(all(N >= 1))]

# 8) Retenciones (total, ponderada, panel) --------------------------------
ret_total <- function(dt, y1, y2) {
  S1 <- dt[anio == y1, unique(p201pcor)]
  S2 <- dt[anio == y2, unique(p201pcor)]
  length(intersect(S1, S2)) / length(S1)
}
ret_total_w <- function(dt, y1, y2, w = "facpob07") {
  base <- dt[anio == y1, .(p201pcor, w = get(w))]; setkey(base, p201pcor)
  seg  <- dt[anio == y2, .(p201pcor)]; seg[, in_next := 1L]; setkey(seg, p201pcor)
  m <- seg[base] # left join sobre base
  m[is.na(in_next), in_next := 0L]
  sum(m$w * m$in_next, na.rm = TRUE) / sum(m$w, na.rm = TRUE)
}
ret_panel <- function(dt, y1, y2, exigir_flag_en_y2 = TRUE) {
  flag <- paste0("perpanel", y2)
  base <- dt[anio == y1 & get(flag) == 1, unique(p201pcor)]
  seg  <- if (exigir_flag_en_y2) dt[anio == y2 & get(flag) == 1, unique(p201pcor)] else dt[anio == y2, unique(p201pcor)]
  length(intersect(base, seg)) / length(base)
}

print(
  data.table(
    transicion  = c("2020→2021","2021→2022","2022→2023","2023→2024"),
    ret_total   = c(ret_total(miembros_long, 2020, 2021),
                    ret_total(miembros_long, 2021, 2022),
                    ret_total(miembros_long, 2022, 2023),
                    ret_total(miembros_long, 2023, 2024)),
    ret_total_w = c(ret_total_w(miembros_long, 2020, 2021),
                    ret_total_w(miembros_long, 2021, 2022),
                    ret_total_w(miembros_long, 2022, 2023),
                    ret_total_w(miembros_long, 2023, 2024)),
    ret_panel   = c(ret_panel(miembros_long, 2020, 2021),
                    ret_panel(miembros_long, 2021, 2022),
                    ret_panel(miembros_long, 2022, 2023),
                    ret_panel(miembros_long, 2023, 2024))
  )
)

# 9) Guardar --------------------------------------------------------------
arrow::write_parquet(
  miembros_long,
  "C:/Users/matia/Desktop/bases de datos/miembros_long_2020_2024.parquet",
  compression = "zstd"
)
fwrite(miembros_long, "C:/Users/matia/Desktop/bases de datos/miembros_long_2020_2024.csv")

cat("\nListo. Panel persona×año con llaves limpias y NUMPANH preservado como enlace de hogar.\n")

