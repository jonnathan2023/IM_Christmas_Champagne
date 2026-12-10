# =============================================================================
# funciones.R: funciones auxiliares para el informe cuantitativo
# Cada función devuelve tablas listas para el informe y verifica los supuestos
# de la prueba antes de elegirla.
# =============================================================================

# ---- Paleta y tema gráfico --------------------------------------------------
col_principal <- "#257de0"
col_gris      <- "#9c9c9c"
pal_likert    <- c("1" = "#ec4647", "2" = "#f5a3a3", "3" = "#cfcfcf",
                   "4" = "#84b9f3", "5" = "#257de0")
pal_cat       <- c("#257de0", "#f47230", "#00b894", "#f2a600",
                   "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")

tema_informe <- function() {
  ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor   = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = "#e6e6e6", linewidth = 0.3),
      axis.text          = ggplot2::element_text(colour = "#444444"),
      plot.caption       = ggplot2::element_text(colour = "#666666", hjust = 0, size = 8),
      legend.position    = "bottom",
      legend.justification = "left",
      legend.text        = ggplot2::element_text(size = 7),
      legend.key.size    = ggplot2::unit(0.35, "cm"),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.margin        = ggplot2::margin(5, 18, 5, 5)
    )
}

fuente_graf <- function(n) stringr::str_wrap(fuente(n), 105)
fuente <- function(n) sprintf("Fuente: encuesta a compradores de espumante para Nochebuena, Zona 8 de Lima (nov. 2026). n = %d.", n)

# Ajuste de etiquetas largas en ejes
envolver <- function(x, ancho = 45) stringr::str_wrap(x, width = ancho)

# Formatos numéricos en español
pct  <- function(x, d = 1) formatC(100 * x, format = "f", digits = d, decimal.mark = ",")
num  <- function(x, d = 2) formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = ".")
pval <- function(p) ifelse(p < 0.001, "< 0,001", formatC(p, format = "f", digits = 3, decimal.mark = ","))
# Valor p para el texto: "< 0,001" o "= 0,012"
pv <- function(p) ifelse(p < 0.001, "< 0,001", paste("=", formatC(p, format = "f", digits = 3, decimal.mark = ",")))

# ---- Intervalo de Wilson para una proporción --------------------------------
ic_wilson <- function(x, n, conf = 0.95) {
  z <- qnorm(1 - (1 - conf) / 2)
  p <- x / n
  centro <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  medio  <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  cbind(li = pmax(0, centro - medio), ls = pmin(1, centro + medio))
}

# ---- Tabla de frecuencias con IC 95 % (Wilson) ------------------------------
tabla_frec <- function(df, var) {
  x <- df[[var]]
  t <- table(x, useNA = "no")
  total <- sum(t)
  ic <- ic_wilson(as.numeric(t), total)
  tibble::tibble(Categoría = names(t), n = as.integer(t), p = as.numeric(t) / total,
                 li = ic[, "li"], ls = ic[, "ls"])
}

fmt_frec <- function(tf) {
  tf |>
    dplyr::mutate(`%` = pct(p), `IC 95 %` = paste0("[", pct(li), "; ", pct(ls), "]")) |>
    dplyr::select(Categoría, n, `%`, `IC 95 %`)
}

graf_barras <- function(tf, titulo = NULL, n_total, ancho = 45) {
  ggplot2::ggplot(tf, ggplot2::aes(x = p, y = stats::reorder(envolver(Categoría, ancho), p))) +
    ggplot2::geom_col(fill = col_principal, width = 0.65) +
    ggplot2::geom_errorbarh(ggplot2::aes(xmin = li, xmax = ls), height = 0.2,
                            colour = "#555555", linewidth = 0.3) +
    ggplot2::geom_text(ggplot2::aes(x = ls, label = paste0(pct(p), " %")),
                       hjust = -0.15, size = 3, colour = "#191919") +
    ggplot2::scale_x_continuous(labels = function(x) paste0(x * 100, " %"),
                                expand = ggplot2::expansion(mult = c(0, 0.15))) +
    ggplot2::labs(x = "Porcentaje de encuestados (barras: IC 95 % de Wilson)", y = NULL,
                  title = titulo, caption = fuente_graf(n_total)) +
    tema_informe()
}

# ---- Resumen de ítems Likert ------------------------------------------------
resumen_likert <- function(df, vars, etiquetas) {
  purrr::map2_dfr(vars, etiquetas, function(v, e) {
    x <- df[[v]]
    tibble::tibble(
      Ítem = e, n = sum(!is.na(x)),
      Mediana = stats::median(x), Q1 = stats::quantile(x, 0.25, type = 7),
      Q3 = stats::quantile(x, 0.75, type = 7),
      Media = mean(x), DE = stats::sd(x),
      `Bottom-2 (%)` = mean(x <= 2) * 100, `Neutral (%)` = mean(x == 3) * 100,
      `Top-2 (%)` = mean(x >= 4) * 100
    )
  })
}

graf_likert <- function(df, vars, etiquetas, titulo = NULL, leyenda) {
  largo <- purrr::map2_dfr(vars, etiquetas, function(v, e)
    tibble::tibble(item = e, valor = factor(df[[v]], levels = 1:5)))
  orden <- largo |> dplyr::group_by(item) |>
    dplyr::summarise(t2b = mean(as.integer(as.character(valor)) >= 4)) |>
    dplyr::arrange(t2b) |> dplyr::pull(item)
  agg <- largo |> dplyr::count(item, valor, .drop = FALSE) |>
    dplyr::group_by(item) |> dplyr::mutate(p = n / sum(n)) |> dplyr::ungroup() |>
    dplyr::mutate(item = factor(envolver(item, 50), levels = envolver(orden, 50)),
                  valor = factor(valor, levels = 5:1))
  ggplot2::ggplot(agg, ggplot2::aes(x = p, y = item, fill = valor)) +
    ggplot2::geom_col(width = 0.65, colour = "white", linewidth = 0.5) +
    ggplot2::geom_text(ggplot2::aes(label = ifelse(p >= 0.07, pct(p, 0), "")),
                       position = ggplot2::position_stack(vjust = 0.5), size = 2.7,
                       colour = "#191919") +
    ggplot2::scale_fill_manual(values = pal_likert, labels = rev(leyenda), name = NULL,
                               guide = ggplot2::guide_legend(reverse = TRUE, ncol = 2, byrow = TRUE)) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(x * 100, " %"),
                                expand = c(0, 0)) +
    ggplot2::labs(x = "Porcentaje de encuestados", y = NULL, title = titulo,
                  caption = fuente_graf(nrow(df))) +
    tema_informe()
}

# ---- Tabla cruzada + chi-cuadrado (con verificación de supuestos) -----------
# Supuesto de Cochran: ninguna frecuencia esperada < 1 y no más del 20 % de
# celdas con esperada < 5. Si no se cumple, se usa la prueba exacta de Fisher
# por simulación de Monte Carlo (B = 20 000 réplicas, semilla fija).
prueba_chi <- function(df, fila, col, B = 20000, semilla = 2026) {
  tab <- table(df[[fila]], df[[col]])
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  n <- sum(tab)
  esp <- suppressWarnings(stats::chisq.test(tab, correct = FALSE)$expected)
  prop_menor5 <- mean(esp < 5); min_esp <- min(esp)
  cumple <- prop_menor5 <= 0.20 && min_esp >= 1
  chi <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
  if (cumple) {
    metodo <- "Chi-cuadrado de Pearson"; p <- chi$p.value
  } else {
    set.seed(semilla)
    p <- stats::fisher.test(tab, simulate.p.value = TRUE, B = B)$p.value
    metodo <- "Exacta de Fisher (Monte Carlo)"
  }
  k <- min(dim(tab))
  v <- sqrt(as.numeric(chi$statistic) / (n * (k - 1)))
  list(tabla = tab, esperadas = esp, n = n, chi2 = as.numeric(chi$statistic),
       gl = as.numeric(chi$parameter), p = p, metodo = metodo,
       v_cramer = v, prop_esp_menor5 = prop_menor5, min_esp = min_esp,
       residuos = chi$stdres)
}

resumen_chi <- function(lista, nombres) {
  purrr::map2_dfr(lista, nombres, function(r, nm) tibble::tibble(
    Cruce = nm, n = r$n, `χ²` = num(r$chi2, 2), gl = r$gl,
    `% esp. < 5` = pct(r$prop_esp_menor5, 0), `Mín. esp.` = num(r$min_esp, 1),
    Prueba = r$metodo, p = r$p, `V de Cramér` = num(r$v_cramer, 3)))
}

# Tabla de % por columna con residuos ajustados marcados (|r| > 1,96)
tabla_cruzada_pct <- function(r) {
  tab <- r$tabla
  pc <- prop.table(tab, 2)
  res <- r$residuos
  out <- matrix(paste0(pct(pc), " %", ifelse(res > 1.96, " (+)", ifelse(res < -1.96, " (−)", ""))),
                nrow = nrow(tab), dimnames = dimnames(tab))
  out <- cbind(Categoría = rownames(tab), out)
  out <- rbind(out, c("Total (n)", as.character(colSums(tab))))
  rownames(out) <- NULL
  out
}

# ---- Kruskal-Wallis + Dunn (Holm) + épsilon² --------------------------------
prueba_kw <- function(df, y, g) {
  d <- df[, c(y, g)]; names(d) <- c("y", "g")
  d$g <- factor(as.character(d$g), levels = unique(as.character(levels(droplevels(df[[g]])))))
  kw <- stats::kruskal.test(y ~ g, data = d)
  n <- nrow(d); H <- as.numeric(kw$statistic)
  eps2 <- H / (n - 1)
  dunn <- rstatix::dunn_test(d, y ~ g, p.adjust.method = "holm")
  list(H = H, gl = as.numeric(kw$parameter), p = kw$p.value, eps2 = eps2, n = n, dunn = dunn,
       medianas = d |> dplyr::group_by(g) |>
         dplyr::summarise(n = dplyr::n(), Mediana = stats::median(y),
                          `Top-2 (%)` = mean(y >= 4) * 100, Media = mean(y), .groups = "drop"))
}

mag_eps2 <- function(e) cut(e, c(-Inf, 0.01, 0.08, 0.26, Inf),
                            labels = c("despreciable", "pequeño", "moderado", "grande"))
mag_v <- function(v, gl_min) {
  # Umbrales de Cohen (1988) para V según gl* = min(f, c) - 1
  u <- switch(as.character(min(gl_min, 3)), "1" = c(.10, .30, .50),
              "2" = c(.07, .21, .35), "3" = c(.06, .17, .29))
  as.character(cut(v, c(-Inf, u, Inf), labels = c("despreciable", "pequeño", "moderado", "grande")))
}
