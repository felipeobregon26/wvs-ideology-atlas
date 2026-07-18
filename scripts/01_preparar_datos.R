# ------------------------------------------------------------------
# 01_preparar_datos.R
# Preparacion de datos WVS Wave 7 para el Atlas de psicologia politica
#
# Flujo: importar .sav -> limpiar missing WVS -> reescalar items 0-100
#        -> fiabilidad (alfa) -> indices compuestos -> agregacion
#        ponderada por pais -> exportar insumos del dashboard.
#
# Requisito previo: descargar el archivo de datos de Wave 7 desde
# worldvaluessurvey.org (requiere registro) y guardarlo en data/raw/.
# El archivo de datos crudos NO se versiona (ver .gitignore).
# ------------------------------------------------------------------

library(haven)
library(tidyverse)
library(psych)

# ------------------------------------------------------------------
# 1. Mapeo item-constructo
#
# IMPORTANTE: los codigos de variable estan deliberadamente en NA.
# Deben completarse verificando el codebook oficial de WVS Wave 7
# (WVSDocumentationWV7) porque los codigos cambian entre olas y
# entre el wave individual y el trend file. El script se detiene
# si queda algun codigo sin confirmar.
#
# La columna `invertir` indica si el item debe recodificarse para
# que valores altos signifiquen mas del constructo.
# ------------------------------------------------------------------

mapeo_items <- tribble(
  ~constructo, ~descripcion,                                              ~codigo, ~invertir,
  # Autoritarismo (proxy RWA): cualidades deseables en los hijos y autoridad
  "aut", "Cualidad en hijos: obediencia (mencionada)",                    NA_character_, FALSE,
  "aut", "Cualidad en hijos: independencia (mencionada)",                 NA_character_, TRUE,
  "aut", "Cualidad en hijos: imaginacion (mencionada)",                   NA_character_, TRUE,
  "aut", "Mayor respeto a la autoridad en el futuro: bueno/malo",         NA_character_, FALSE,
  # Dominancia social (proxy SDO)
  "sdo", "Los ingresos deberian ser mas iguales vs. mas diferenciados",   NA_character_, FALSE,
  "sdo", "Tener un lider fuerte que no se preocupe de parlamento",        NA_character_, FALSE,
  # Estatismo economico
  "est", "Propiedad estatal vs. privada de empresas",                     NA_character_, FALSE,
  "est", "El gobierno deberia asumir mas responsabilidad por el bienestar", NA_character_, FALSE,
  # Apertura migratoria
  "mig", "Inmigrantes como vecinos no deseados (mencionado)",             NA_character_, TRUE,
  "mig", "Politica migratoria preferida (abierta a prohibitiva)",         NA_character_, TRUE,
  "mig", "Efecto de los inmigrantes en el desarrollo del pais",           NA_character_, FALSE,
  # Etnocentrismo (tipo Kaufmann)
  "etn", "Orgullo nacional",                                              NA_character_, FALSE,
  "etn", "Personas de otra religion como vecinos no deseados",            NA_character_, FALSE,
  "etn", "Personas de otra raza como vecinos no deseados",                NA_character_, FALSE
)

# Variables de diseno: confirmar tambien en el codebook.
# Candidatos habituales: B_COUNTRY_ALPHA (pais, ISO3), S017 o W_WEIGHT
# (ponderador), A_WAVE u ola equivalente en el trend file.
var_pais <- NA_character_
var_peso <- NA_character_
var_ola  <- NA_character_

codigos_pendientes <- c(
  mapeo_items$codigo[is.na(mapeo_items$codigo)],
  if (is.na(var_pais)) "var_pais",
  if (is.na(var_peso)) "var_peso",
  if (is.na(var_ola))  "var_ola"
)
if (length(codigos_pendientes) > 0 || any(is.na(mapeo_items$codigo))) {
  stop(
    "Hay codigos de variable sin confirmar contra el codebook oficial. ",
    "Completar `mapeo_items$codigo`, `var_pais`, `var_peso` y `var_ola` ",
    "antes de ejecutar. Este control existe para no asumir codigos de memoria."
  )
}

# ------------------------------------------------------------------
# 2. Importacion
# ------------------------------------------------------------------

ruta_datos <- "data/raw/WVS_Cross-National_Wave_7.sav"
if (!file.exists(ruta_datos)) {
  stop("No se encontro ", ruta_datos, ". Ver data/README.md para instrucciones de descarga.")
}

wvs_crudo <- read_sav(ruta_datos)

wvs <- wvs_crudo |>
  select(
    pais = all_of(var_pais),
    peso = all_of(var_peso),
    ola  = all_of(var_ola),
    all_of(mapeo_items$codigo)
  ) |>
  mutate(pais = as.character(pais))

# ------------------------------------------------------------------
# 3. Limpieza de codigos de no respuesta
# En WVS los valores negativos codifican missing (no sabe, no responde,
# no aplica, no preguntado en el pais). Se llevan todos a NA.
# ------------------------------------------------------------------

wvs <- wvs |>
  mutate(across(all_of(mapeo_items$codigo), \(x) if_else(x < 0, NA_real_, as.numeric(x))))

# ------------------------------------------------------------------
# 4. Reescalamiento de items a 0-100 e inversion
# Cada item se lleva a un rango comun mediante min-max sobre el rango
# teorico observado del item, y se invierte cuando corresponde para
# que valores altos siempre indiquen mas del constructo.
# ------------------------------------------------------------------

reescalar_item <- function(x, invertir) {
  rango <- range(x, na.rm = TRUE)
  y <- (x - rango[1]) / (rango[2] - rango[1]) * 100
  if (invertir) 100 - y else y
}

for (i in seq_len(nrow(mapeo_items))) {
  cod <- mapeo_items$codigo[i]
  wvs[[cod]] <- reescalar_item(wvs[[cod]], mapeo_items$invertir[i])
}

# ------------------------------------------------------------------
# 5. Fiabilidad por constructo (alfa de Cronbach)
# Con dos items se reporta correlacion inter-item en lugar de alfa;
# el resumen queda documentado en outputs/ para el README metodologico.
# ------------------------------------------------------------------

fiabilidad <- mapeo_items |>
  distinct(constructo) |>
  pull(constructo) |>
  map_dfr(function(cons) {
    items <- mapeo_items |> filter(constructo == cons) |> pull(codigo)
    m <- wvs |> select(all_of(items)) |> drop_na()
    if (length(items) >= 3) {
      a <- psych::alpha(m, check.keys = FALSE)
      tibble(constructo = cons, n_items = length(items),
             indicador = "alfa", valor = a$total$raw_alpha)
    } else {
      tibble(constructo = cons, n_items = length(items),
             indicador = "r_interitem", valor = cor(m)[1, 2])
    }
  })

write_csv(fiabilidad, "outputs/fiabilidad_constructos.csv")

# ------------------------------------------------------------------
# 6. Indices compuestos a nivel individual
# Media de items del constructo, exigiendo al menos la mitad de los
# items respondidos para no imputar de facto con casos muy incompletos.
# ------------------------------------------------------------------

indice_fila <- function(datos, items) {
  m <- as.matrix(datos[, items])
  respondidos <- rowSums(!is.na(m))
  out <- rowMeans(m, na.rm = TRUE)
  out[respondidos < ceiling(length(items) / 2)] <- NA_real_
  out
}

constructos <- unique(mapeo_items$constructo)
for (cons in constructos) {
  items <- mapeo_items |> filter(constructo == cons) |> pull(codigo)
  wvs[[paste0("ind_", cons)]] <- indice_fila(wvs, items)
}

# ------------------------------------------------------------------
# 7. Agregacion ponderada por pais y ola
# ------------------------------------------------------------------

media_ponderada <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

indices_pais <- wvs |>
  group_by(pais, ola) |>
  summarise(
    n = n(),
    across(starts_with("ind_"), \(x) media_ponderada(x, peso)),
    .groups = "drop"
  ) |>
  pivot_longer(starts_with("ind_"),
               names_to = "constructo", names_prefix = "ind_",
               values_to = "valor")

# Correlaciones entre constructos a nivel individual, por ola,
# para la matriz del dashboard (evita la falacia ecologica de
# correlacionar solo medias nacionales; se exportan ambas versiones).
correlaciones_individual <- wvs |>
  select(ola, starts_with("ind_")) |>
  group_by(ola) |>
  group_modify(\(d, g) {
    m <- cor(select(d, starts_with("ind_")), use = "pairwise.complete.obs")
    as_tibble(m, rownames = "constructo_x") |>
      pivot_longer(-constructo_x, names_to = "constructo_y", values_to = "r")
  }) |>
  ungroup() |>
  mutate(across(starts_with("constructo"), \(x) str_remove(x, "^ind_")))

write_csv(indices_pais, "outputs/indices_pais.csv")
write_csv(correlaciones_individual, "outputs/correlaciones_individual.csv")
saveRDS(list(indices_pais = indices_pais,
             correlaciones = correlaciones_individual,
             fiabilidad = fiabilidad,
             mapeo = mapeo_items),
        "outputs/insumos_dashboard.rds")

message("Listo: insumos exportados a outputs/. Paises: ",
        n_distinct(indices_pais$pais),
        " | Olas: ", paste(sort(unique(indices_pais$ola)), collapse = ", "))
