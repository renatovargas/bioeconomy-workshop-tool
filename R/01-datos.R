# Data and classification
# =====================
# The flat base (data/ arg_scn.rds ) and lookups (data / arg_lookups.xlsx) come
# workshop-bioeconomic repository; scripts/ actualizar-datos.R copies them.

ruta_lookups <- "data/arg_lookups.xlsx"
english <- read_english_labels(ruta_lookups)
terms <- c(english_terms, english$terms)
en <- function(x) label_en(x, terms)
label_choices <- function(x) setNames(x, en(x))

english_columns <- function(data) {
  names(data) <- en(names(data))
  data
}

english_bio_table <- function(data) {
  names(data) <- vapply(strsplit(names(data), " | ", fixed = TRUE), function(parts) {
    paste(en(parts), collapse = " | ")
  }, "")
  data[["Bioeconomy category"]] <- en(data[["Bioeconomy category"]])
  data[["Row"]] <- en(data[["Row"]])
  data
}

english_changes <- function(changes) {
  if (!nrow(changes)) return(tibble(Type = character(), Code = character(), Name = character(),
                                    Before = character(), After = character()))
  transmute(changes, Type = en(tipo), Code = cod, Name = nombre, Before = en(antes), After = en(despues))
}

categorias <- readxl::read_excel(ruta_lookups, sheet = "categorias", col_types = "text")
niveles_bio <- categorias$Categoría
B_BIO <- niveles_bio[1]
B_PAR <- niveles_bio[2]
B_FUE <- niveles_bio[3]
COL_BIO <- setNames(categorias$Color, niveles_bio)
TINTE_BIO <- setNames(c("#DCEFE8", "#FBEFD9", "#E3EDF8"), niveles_bio)

lk_productos <- readxl::read_excel(ruta_lookups, sheet = "productos", col_types = "text") |>
  transmute(
    tipo = "Producto",
    cod = `Código Nomenclatura Local de Productos`,
    nombre = if_else(cod == "217/218", "Oilcake and cotton linters", str_trunc(`Product label (English)`, 60)),
    completo = `Product label (English)`,
    original = `Nomenclatura Local de Productos`,
    grupo = `Product group (English)`,
    cat = niveles_bio[as.integer(`Código Bioeconomía Productos`)],
    desde = as.integer(Desde), hasta = as.integer(Hasta),
    orden = as.integer(Orden)
  )

lk_actividades <- readxl::read_excel(ruta_lookups, sheet = "actividades", col_types = "text") |>
  transmute(
    tipo = "Actividad",
    cod = `Código Clasificación Actividades`,
    nombre = str_trunc(`Activity label (English)`, 60),
    completo = `Activity label (English)`,
    original = `Descripción Actividades`,
    grupo = `Compact ISIC group (English)`,
    cat = niveles_bio[as.integer(`Código Bioeconomía Actividades`)],
    desde = as.integer(Desde), hasta = as.integer(Hasta),
    orden = as.integer(Orden)
  )

scn <- readRDS("data/arg_scn.rds")
ANIOS <- sort(unique(scn$Año))
ANIO_MAX <- max(ANIOS)

# Original classification: two vectors with name, code -> category
clasif_original <- list(
  productos = setNames(lk_productos$cat, lk_productos$cod),
  actividades = setNames(lk_actividades$cat, lk_actividades$cod)
)

# Apply a classification to the base: replace categories by code
aplicar_clasif <- function(d, clasif) {
  es_p <- d$`Tipo fila` == "Producto"
  es_a <- d$`Tipo columna` == "Actividad"
  bp <- d$`Bioeconomía Productos`
  ba <- d$`Bioeconomía Actividades`
  bp[es_p] <- unname(clasif$productos[d$`Código fila`[es_p]])
  ba[es_a] <- unname(clasif$actividades[d$`Código columna`[es_a]])
  d$`Bioeconomía Productos` <- bp
  d$`Bioeconomía Actividades` <- ba
  d
}

# Differences between classification and original classification
cambios_clasif <- function(clasif) {
  f <- function(nuevo, orig, lk, tipo) {
    k <- names(nuevo)[nuevo != orig[names(nuevo)]]
    if (!length(k)) return(tibble())
    lk |> filter(cod %in% k) |> transmute(tipo = tipo, cod, nombre, antes = cat, despues = unname(nuevo[cod]))
  }
  bind_rows(
    f(clasif$productos, clasif_original$productos, lk_productos, "Producto"),
    f(clasif$actividades, clasif_original$actividades, lk_actividades, "Actividad")
  )
}
