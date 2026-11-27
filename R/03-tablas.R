# Tables in HTML and reactable
# ==========================

num <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",", decimal.mark = ".")
pct <- function(x, d = 1) ifelse(is.na(x), "–", paste0(num(100 * x, d), "%"))
pp <- function(x, d = 1) { r <- round(100 * x, d); ifelse(is.na(x), "–", paste0(ifelse(r > 0, "+", ""), num(r + 0, d), " pp")) }
celda <- function(x) ifelse(is.na(x) | abs(x) < 0.5, "", num(x))

pill <- function(cat) {
  k <- match(cat, niveles_bio)
  ifelse(is.na(k), "", paste0("<span class='pill p", k, "'>", en(cat), "</span>"))
}

pill_corta <- function(cat) {
  k <- match(cat, niveles_bio)
  ifelse(is.na(k), "", paste0("<span class='pill p", k, "' title='", en(cat), "'>", c("Bio", "Partial", "Outside")[k], "</span>"))
}

# Bioeconomic table of supply or use
cuadro_bio_html <- function(t, va = NULL) {
  otras <- setdiff(names(t), c("Bio", "Fila", COLS_ACT, "Total"))
  nums <- c(COLS_ACT, otras, "Total")
  etq <- en(str_replace(COLS_ACT, ".* \\| ", "")) |> str_remove("^[A-D]([–-][A-S])? ") |> str_replace("Manufactures", "Manufacturing")
  cab1 <- paste0(
    "<tr><th rowspan='2' class='izq'></th>",
    "<th colspan='2' class='hc1'>", en(B_BIO), "</th><th colspan='2' class='hc2'>", en(B_PAR), "</th><th colspan='3' class='hc3'>", en(B_FUE), "</th>",
    paste0("<th rowspan='2'>", en(otras), "</th>", collapse = ""), "<th rowspan='2'>Total</th></tr>"
  )
  cab2 <- paste0("<tr>", paste0("<th class='hc", c(1, 1, 2, 2, 3, 3, 3), " sub'>", etq, "</th>", collapse = ""), "</tr>")
  fila <- function(et, v, cl) paste0("<tr class='", cl, "'><td class='izq'>", et, "</td>", paste0("<td>", celda(v), "</td>", collapse = ""), "</tr>")
  cuerpo <- character()
  for (k in seq_along(niveles_bio)) {
    g <- t[t$Bio == niveles_bio[k], ]
    cuerpo <- c(cuerpo, fila(en(niveles_bio[k]), colSums(g[, nums]), paste0("subtotal s", k)))
    for (i in seq_len(nrow(g))) cuerpo <- c(cuerpo, fila(paste0("&ensp;", en(g$Fila[i])), as.numeric(g[i, nums]), ""))
  }
  r <- t[t$Bio == "No aplica", ]
  for (i in seq_len(nrow(r))) cuerpo <- c(cuerpo, fila(en(r$Fila[i]), as.numeric(r[i, nums]), ""))
  cuerpo <- c(cuerpo, fila(if (is.null(va)) "Total supply" else "Total use", colSums(t[, nums]), "total"))
  if (!is.null(va)) {
    v <- coalesce(va$v[match(COLS_ACT, va$Col)], 0)
    cuerpo <- c(cuerpo, fila("Gross value added", c(v, rep(NA, length(otras)), sum(v)), "total"))
  }
  HTML(paste0("<div class='tabla-scroll'><table class='cou bio'><thead>", cab1, cab2, "</thead><tbody>", paste(cuerpo, collapse = ""), "</tbody></table></div>"))
}

cuadro_va_ci_html <- function(t) {
  ind <- function(et, x, cl = "", f = celda, tot = sum(x)) paste0("<tr class='", cl, "'><td class='izq'>", et, "</td>", paste0("<td>", f(x), "</td>", collapse = ""), "<td>", f(tot), "</td></tr>")
  HTML(paste0(
    "<div class='tabla-scroll'><table class='cou'><thead><tr><th class='izq'></th>",
    paste0("<th>", t$Seccion, "<br>", en(t$Nombre), "</th>", collapse = ""), "<th>Total</th></tr></thead><tbody>",
    ind("Intermediate consumption", t$ci),
    ind("Of which, bioeconomy inputs", t$ci_bio),
    ind("Bioeconomy share of intermediate consumption", t$pct_bio, "subtotal s1", pct, sum(t$ci_bio) / sum(t$ci)),
    ind("Gross value added", t$va),
    ind("Bioeconomy value added by intermediate consumption", t$va_bio, "total"),
    ind("Share of section value added", t$va_bio / t$va, "", pct, sum(t$va_bio) / sum(t$va)),
    "</tbody></table></div>"
  ))
}

cuadro_va_act_html <- function(v) {
  fila <- function(et, x, cl = "", f = celda) paste0("<tr class='", cl, "'><td class='izq'>", et, "</td>", paste0("<td>", f(x), "</td>", collapse = ""), "<td>", f(sum(x)), "</td></tr>")
  HTML(paste0(
    "<div class='tabla-scroll'><table class='cou'><thead><tr><th class='izq'>Activities</th>",
    paste0("<th class='hc", seq_along(v$Bio), "'>", en(v$Bio), "</th>", collapse = ""), "<th>Total</th></tr></thead><tbody>",
    fila("(+) Gross output", v$Producción),
    fila("(−) Intermediate consumption", v$`Consumo intermedio`),
    fila("(=) Gross value added", v$`Valor agregado`, "total"),
    fila("Share", v$pct_va, "subtotal s1", pct),
    "</tbody></table></div>"
  ))
}

# Reactable theme
tema_tabla <- reactableTheme(
  color = "#1F2A2E", borderColor = "#E3E8E6", stripedColor = "#F7FAF9", highlightColor = "#EEF5F2",
  headerStyle = list(background = "#0B4A3A", color = "#fff", fontWeight = 600, borderColor = "#0B4A3A"),
  searchInputStyle = list(borderRadius = "999px", width = "100%", padding = "0.35rem 0.9rem"),
  cellPadding = "0.42rem 0.6rem"
)

col_pill <- function(nombre = "Category", minWidth = 190) {
  colDef(name = nombre, html = TRUE, minWidth = minWidth, cell = function(v) pill(v),
         filterInput = NULL)
}

barra_peso <- function(max_s) {
  function(value, index) {
    w <- if (max_s > 0) 100 * value / max_s else 0
    htmltools::div(class = "peso-celda",
      htmltools::span(class = "mini-barra", htmltools::span(style = sprintf("width:%.1f%%", w))),
      htmltools::span(pct(value)))
  }
}
