# Control de calidad del catalogo de enfermedades (0.7.7) ---------------------------------------------
# Objetivo: que un mapeo de codigos incompleto se detecte en el QC, con nombres, y no al comparar sitios.

.lox_norm_label <- function(x) gsub("^_+|_+$", "", gsub("[^A-Z0-9]+", "_", toupper(trimws(as.character(x)))))

#' QC del catalogo: una fila por categoria de LOXO_DIS60
#'
#' Columnas: `categoria`, `filas` y `personas` (en todo el fichero; recuentos pequenos suprimidos), `anio_min`/`anio_max`
#' del diagnostico, `prev_basal` (cohorte a 1 de enero de `year_first`), `prev_ref` (Navarra) y `estado`:
#' `AUSENTE` (ninguna fila en el fichero), `SIN_CASOS_BASAL` (hay filas pero ningun caso basal, con referencia >= 1 %),
#' `MUY_BAJA` (< 25 % de la referencia, referencia >= 2 %), `MUY_ALTA` (> 4 x la referencia, prevalencia >= 2 %) u `OK`.
#' El estado compara con UN sitio de referencia: orienta, no sentencia.
#' @param cdm salida de `lox_read_cdm`; @param cfg configuracion; @param cohort salida de `lox_build_cohort`
#' @export
lox_qc_catalogo <- function(cdm, cfg, cohort) {
  mc <- cfg$disclosure$min_cell
  enf <- cdm$enf[code %in% LOXO_DIS60]
  by_all <- enf[, .(filas = .N, personas = uniqueN(id),
                    anio_min = suppressWarnings(min(as.integer(format(dx_date, "%Y")), na.rm = TRUE)),
                    anio_max = suppressWarnings(max(as.integer(format(dx_date, "%Y")), na.rm = TRUE))), by = code]
  base <- as.Date(sprintf("%d-01-01", cfg$cohort$year_first))
  ce <- cohort$enf[dx_date <= base, .(n_pos = uniqueN(id)), by = code]
  n <- nrow(cohort$cohorte)
  out <- data.table(categoria = LOXO_DIS60)
  out <- merge(out, by_all, by.x = "categoria", by.y = "code", all.x = TRUE)
  out <- merge(out, ce, by.x = "categoria", by.y = "code", all.x = TRUE)
  out[is.na(filas), `:=`(filas = 0L, personas = 0L)]
  out[is.na(n_pos), n_pos := 0L]
  out[, prev_basal := n_pos / n]
  out[, prev_ref := as.numeric(LOXO_REF_PREV[categoria])]
  out[, estado := "OK"]
  out[prev_ref >= 0.02 & prev_basal > 0 & prev_basal < 0.25 * prev_ref, estado := "MUY_BAJA"]
  out[prev_ref > 0 & prev_basal >= 0.02 & prev_basal > 4 * prev_ref, estado := "MUY_ALTA"]
  out[prev_ref >= 0.01 & n_pos == 0 & filas > 0, estado := "SIN_CASOS_BASAL"]
  out[filas == 0, estado := "AUSENTE"]
  # supresion de celdas pequenas (recuentos y fechas extremas de pocas personas)
  sup <- function(v) ifelse(v > 0 & v < mc, NA_integer_, as.integer(v))
  out[, `:=`(filas = sup(filas), personas = sup(personas))]
  out[is.na(personas) | personas < mc, `:=`(anio_min = NA_integer_, anio_max = NA_integer_)]
  out[n_pos > 0 & n_pos < mc, prev_basal := NA_real_]
  out[, n_pos := NULL]
  out[, `:=`(prev_basal = round(prev_basal, 4), prev_ref = round(prev_ref, 4))]
  out[]
}

#' Etiquetas de EnfC que NO estan en el catalogo, con una sugerencia
#'
#' Devuelve las 25 mas frecuentes (recuento suprimido si < `min_cell`) y, cuando es posible, la categoria del
#' catalogo a la que se parece (misma etiqueta tras quitar mayusculas/espacios/acentos de puntuacion, o muy cercana).
#' @export
lox_qc_desconocidos <- function(cdm, cfg) {
  mc <- cfg$disclosure$min_cell
  u <- cdm$enf[!code %in% LOXO_DIS60 & !is.na(code), .N, by = code][order(-N)]
  if (!nrow(u)) return(data.table(etiqueta = character(), filas = integer(), sugerencia = character()))
  u <- head(u, 25)
  nrm <- .lox_norm_label(u$code); cat60 <- LOXO_DIS60
  sug <- vapply(seq_len(nrow(u)), function(i) {
    ex <- cat60[.lox_norm_label(cat60) == nrm[i]]
    if (length(ex)) return(ex[1])
    d <- as.integer(utils::adist(nrm[i], cat60))
    if (min(d) <= 3) cat60[which.min(d)] else NA_character_
  }, "")
  data.table(etiqueta = substr(as.character(u$code), 1, 80), filas = ifelse(u$N < mc, NA_integer_, as.integer(u$N)), sugerencia = sug)
}

# filas resumen que se anaden a qc.csv (check / value / flag)
.lox_qc_catalogo_rows <- function(qcat) {
  r <- list(); add <- function(check, value, flag = "OK") r[[length(r) + 1L]] <<- data.table(check = check, value = as.character(value), flag = flag)
  lst <- function(v) if (length(v)) paste0(length(v), " (", paste(head(v, 12), collapse = ", "), if (length(v) > 12) paste0(", ... y ", length(v) - 12, " mas; ver qc_catalogo.csv") else "", ")") else "0"
  aus <- qcat[estado == "AUSENTE", categoria]; sc <- qcat[estado == "SIN_CASOS_BASAL", categoria]
  mb <- qcat[estado == "MUY_BAJA", categoria]; ma <- qcat[estado == "MUY_ALTA", categoria]
  add("catalogo_categorias_ausentes", lst(aus), if (length(aus)) "WARN" else "OK")
  add("catalogo_sin_casos_basales", lst(sc), if (length(sc)) "WARN" else "OK")
  add("catalogo_prevalencia_muy_baja_vs_referencia", length(mb), if (length(mb) >= 5) "WARN" else "OK")
  add("catalogo_prevalencia_muy_alta_vs_referencia", length(ma), if (length(ma) >= 5) "WARN" else "OK")
  rbindlist(r)
}

#' Discrepancias de prevalencia basal entre sitios (nodo central)
#'
#' Para cada sitio y categoria compara con la mediana de los OTROS sitios. `AUSENTE_EN_SITIO`: 0 casos y los demas >= 1 %;
#' `MUY_BAJA`: < 25 % de la mediana (mediana >= 2 %); `MUY_ALTA`: > 4 x la mediana (prevalencia >= 2 %).
#' @param pv tabla con site, node, n_pos, n, prev (prevalence_by_site.csv)
#' @export
lox_prev_flags <- function(pv) {
  pv <- as.data.table(pv); sites <- unique(pv$site)
  if (length(sites) < 2) return(data.table(site = character(), node = character(), prev = numeric(), mediana_otros = numeric(), razon = numeric(), flag = character()))
  res <- rbindlist(lapply(sites, function(s) {
    o <- pv[site != s & !is.na(prev), .(med = stats::median(prev)), by = node]
    x <- merge(pv[site == s, .(site, node, prev, n_pos)], o, by = "node")
    x[, .(site, node, prev = ifelse(is.na(prev) & n_pos == 0, 0, prev), mediana_otros = med)]
  }))
  res <- res[!is.na(prev)]
  res[, razon := ifelse(mediana_otros > 0, prev / mediana_otros, NA_real_)]
  res[, flag := "OK"]
  res[mediana_otros >= 0.02 & prev < 0.25 * mediana_otros, flag := "MUY_BAJA"]
  res[prev >= 0.02 & mediana_otros > 0 & prev > 4 * mediana_otros, flag := "MUY_ALTA"]
  res[mediana_otros >= 0.01 & prev == 0, flag := "AUSENTE_EN_SITIO"]
  res[, `:=`(prev = round(prev, 4), mediana_otros = round(mediana_otros, 4), razon = round(razon, 3))]
  res[flag != "OK"][order(site, flag, -mediana_otros)]
}
