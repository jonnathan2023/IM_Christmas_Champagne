# =============================================================================
# 01_depuracion.R
# Estudio cuantitativo: Champán en Nochebuena (Zona 8 de Lima, NSE B y C)
# Grupo: Los Galácticos, Investigación de Mercados 2026-II (UNALM)
#
# Qué hace este script:
#   1. Lee la base ORIGINAL exportada de Google Forms (no la modifica).
#   2. Renombra las variables según el libro de códigos (P1...D4).
#   3. Elimina los registros duplicados por error de registro: respuestas que
#      coinciden en al menos 28 de las 29 preguntas (difieren en <= 1). Se
#      conserva el primer envío (marca temporal más antigua) de cada grupo.
#   4. Asigna niveles ordenados a las variables ordinales y separa la pregunta
#      de respuesta múltiple P13 en variables dicotómicas (0/1).
#   5. Exporta:
#        Data/clean/encuesta_champagne_depurada.csv  (etiquetas en texto)
#        Data/clean/encuesta_champagne_codificada.csv (códigos numéricos)
#        Data/clean/encuesta_champagne_depurada.rds  (con factores, para el Rmd)
#        Data/clean/registro_duplicados.csv          (bitácora de exclusiones)
#        Data/libro_codigos.csv                      (libro de códigos)
#
# Ejecución: abrir en RStudio con el directorio de trabajo en "cuantitativo/"
#            (o ejecutar  Rscript analisis/01_depuracion.R  desde "cuantitativo/").
# =============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(readr, dplyr, tidyr, stringr, purrr, tibble)

ruta_raw   <- "Data/encuesta_champagne.csv"
dir_clean  <- "Data/clean"
dir.create(dir_clean, showWarnings = FALSE, recursive = TRUE)

# -----------------------------------------------------------------------------
# 1. Lectura de la base original
# -----------------------------------------------------------------------------
raw <- read_csv(ruta_raw, col_types = cols(.default = col_character()),
                locale = locale(encoding = "UTF-8"))
stopifnot(ncol(raw) == 30)

nombres <- c(
  "marca_temporal",
  "edad", "distrito", "f5_compro",
  "p1_motivacion",
  "p2_1_solemnidad", "p2_2_integra", "p2_3_indispensable",
  "p2_4_costumbre", "p2_5_reemplazable",
  "p3_personificacion",
  "p4_sabor", "p5_marca",
  "p6_1_sabor", "p6_2_marca", "p6_3_precio", "p6_4_garantia", "p6_5_empaque",
  "p7_marca_nueva",
  "p8_canal", "p9_razon_canal", "p10_anticipacion", "p11_botellas",
  "p12_precio_botella", "p13_condicion_pagar_mas", "p14_sustituto",
  "d1_genero", "d2_personas_mesa", "d3_educacion_jefe", "d4_ingreso"
)
preguntas_originales <- names(raw)
names(raw) <- nombres

raw <- raw %>%
  mutate(fila_original = row_number() + 1L,   # fila en el CSV (1 = encabezado)
         marca_temporal = as.POSIXct(marca_temporal,
                                     format = "%d/%m/%Y %H:%M:%S",
                                     tz = "America/Lima")) %>%
  relocate(fila_original)

# -----------------------------------------------------------------------------
# 2. Duplicados por error de registro (difieren en <= 1 de las 29 respuestas)
# -----------------------------------------------------------------------------
vars_resp <- nombres[-1]
m <- as.matrix(raw[, vars_resp])
n <- nrow(m)

pares <- list()
for (i in 1:(n - 1)) {
  dif <- rowSums(m[(i + 1):n, , drop = FALSE] != matrix(m[i, ], nrow = n - i,
                                                         ncol = ncol(m), byrow = TRUE))
  j <- which(dif <= 1) + i
  if (length(j)) pares[[length(pares) + 1]] <- tibble(a = i, b = j, n_dif = dif[j - i])
}
pares <- bind_rows(pares)

# Grupos de duplicados (componentes conexos de los pares)
grupo <- seq_len(n)
buscar <- function(x) { while (grupo[x] != x) x <- grupo[x]; x }
for (k in seq_len(nrow(pares))) {
  ra <- buscar(pares$a[k]); rb <- buscar(pares$b[k])
  if (ra != rb) grupo[max(ra, rb)] <- min(ra, rb)
}
grupo <- vapply(seq_len(n), buscar, integer(1))

raw <- raw %>%
  mutate(grupo_dup = grupo) %>%
  group_by(grupo_dup) %>%
  mutate(tam_grupo = n(),
         conservar = row_number(marca_temporal) == 1L) %>%   # primer envío del grupo
  ungroup()

registro <- raw %>%
  filter(tam_grupo > 1) %>%
  arrange(grupo_dup, marca_temporal) %>%
  transmute(grupo_dup, fila_original,
            marca_temporal = format(marca_temporal, "%d/%m/%Y %H:%M:%S"),
            accion = if_else(conservar, "Conservado", "Eliminado (duplicado)"))
write_excel_csv(registro, file.path(dir_clean, "registro_duplicados.csv"))

datos <- raw %>% filter(conservar) %>% select(-grupo_dup, -tam_grupo, -conservar)

cat("Registros originales:", n, "\n")
cat("Pares con <= 1 diferencia:", nrow(pares), "\n")
cat("Registros eliminados por duplicado:", n - nrow(datos), "\n")
cat("Registros en la base depurada:", nrow(datos), "\n")

# -----------------------------------------------------------------------------
# 3. Niveles de las variables (orden del cuestionario)
# -----------------------------------------------------------------------------
niveles <- list(
  edad = c("20 a 34 años", "35 a 49 años", "50 a 64 años", "65 a 75 años"),
  distrito = c("Surquillo", "Barranco", "Chorrillos", "San Juan de Miraflores"),
  f5_compro = c("Sí"),
  p1_motivacion = c(
    "Celebrar la unión y el reencuentro de toda la familia en la mesa",
    "Agradecer por la salud, el trabajo y los logros del año que termina",
    "Mantener viva la tradición familiar y recordar a los seres queridos ausentes",
    "Conmemorar el significado religioso del nacimiento del Niño Jesús",
    "Marcar una pausa frente al estrés laboral del año y dar inicio a la celebración"),
  p3_personificacion = c(
    "Una figura mayor de respeto y tradición (como el abuelo de la familia)",
    "Un familiar carismático, elegante y cercano que anima la reunión (como un tío alegre)",
    "Un viejo amigo de toda la vida que nos trae recuerdos nostálgicos",
    "Un invitado agradable y bien arreglado que acompaña, pero no es el centro de atención"),
  p4_sabor = c(
    "Dulce (ej. Moscato / Asti)",
    "Semiseco o ligeramente dulce (ej. Demi-Sec)",
    "Rosado espumante (Rosé)",
    "Seco o muy seco (Brut / Extra Brut)",
    "No me fijo en el nivel de dulzor al comprar"),
  p5_marca = c(
    "Riccadonna", "Santiago Queirolo (Espumante / Primado)",
    "Tabernero (Especial / Vittoria)", "Tacama", "Freixenet", "Chandon",
    "No tengo una marca fija; elijo según el precio o la oferta disponible en ese momento"),
  p7_marca_nueva = c(
    "No la compraría; en Nochebuena prefiero ir a la segura con mi marca conocida",
    "La compraría para probar o decorar la mesa, pero llevaría también mi marca conocida de respaldo",
    "Solo la compraría si antes me ofrecen una degustación en la tienda o me la recomienda alguien de confianza",
    "Solo la compraría si es para darla como regalo, pero para el consumo de mi casa llevaría la tradicional",
    "Sí la compraría en reemplazo de mi marca conocida para probar algo diferente"),
  p8_canal = c(
    "Supermercados (Plaza Vea, Metro, Tottus, Wong, Vivanda)",
    "Licorerías formales o especializadas (ej. El Pozito, Almendariz)",
    "Mercados mayoristas o distribuidores (ej. Mesa Redonda, compra por cajas)",
    "Bodegas cercanas a mi domicilio o minimarkets (Tambo, Mass, Oxxo)"),
  p9_razon_canal = c(
    "Porque aprovecho para hacer ahí mismo toda la compra de víveres para la cena navideña",
    "Porque me da seguridad y garantía de que el licor es auténtico y no está adulterado",
    "Porque encuentro mejores precios, ofertas o promociones",
    "Por la cercanía a mi domicilio y el ahorro de tiempo",
    "Porque me permite ver y comparar físicamente las botellas y etiquetas"),
  p10_anticipacion = c(
    "Con más de 2 semanas de anticipación (primera quincena de diciembre o antes)",
    "Con 1 semana de anticipación (entre el 16 y el 20 de diciembre)",
    "Entre 2 y 3 días antes (del 21 al 23 de diciembre)",
    "El mismo 24 de diciembre"),
  p11_botellas = c("1 botella", "2 botellas", "3 botellas", "4 o más botellas"),
  p12_precio_botella = c("Menos de S/ 25", "Entre S/ 25 y S/ 40", "Entre S/ 41 y S/ 60",
                         "Entre S/ 61 y S/ 85", "Entre S/ 86 y S/ 110", "Más de S/ 110"),
  p14_sustituto = c(
    "Vino tinto o blanco (semiseco / dulce)", "Sidra tradicional",
    "Otra marca de espumante más económica pero con garantía de fábrica",
    "Cerveza", "Pisco, ron, whisky o cocteles preparados",
    "No lo reemplazaría; buscaría en otras tiendas hasta encontrar mi champán preferido"),
  d1_genero = c("Masculino", "Femenino"),
  d2_personas_mesa = c("2 a 4 personas", "5 a 8 personas", "9 a 12 personas",
                       "Más de 12 personas"),
  d3_educacion_jefe = c("Primaria o Secundaria", "Superior Técnico (completo o incompleto)",
                        "Superior Universitario incompleto", "Superior Universitario completo",
                        "Posgrado (Maestría / Doctorado)"),
  d4_ingreso = c("De S/ 2,000 a S/ 3,500", "De S/ 3,501 a S/ 5,500", "De S/ 5,501 a S/ 8,500")
)
ordinales <- c("edad", "p10_anticipacion", "p11_botellas", "p12_precio_botella",
               "d2_personas_mesa", "d3_educacion_jefe", "d4_ingreso")

# Control: toda respuesta debe pertenecer a las opciones del cuestionario
for (v in names(niveles)) {
  fuera <- setdiff(unique(datos[[v]]), niveles[[v]])
  if (length(fuera)) stop("Valores no previstos en ", v, ": ", paste(fuera, collapse = " | "))
}

likert <- c("p2_1_solemnidad", "p2_2_integra", "p2_3_indispensable", "p2_4_costumbre",
            "p2_5_reemplazable", "p6_1_sabor", "p6_2_marca", "p6_3_precio",
            "p6_4_garantia", "p6_5_empaque")
stopifnot(all(unlist(datos[, likert]) %in% as.character(1:5)))

# -----------------------------------------------------------------------------
# 4. P13: respuesta múltiple (hasta 2 opciones) -> 5 variables 0/1
# -----------------------------------------------------------------------------
opciones_p13 <- c(
  p13_sabor    = "Que me garantice un sabor superior y burbujas más finas",
  p13_marca    = "Que sea una marca de prestigio reconocido",
  p13_pack     = "Que venga en un pack promocional (ej. Dúo Pack de 2 botellas o con copas incluidas)",
  p13_estuche  = "Que tenga un estuche de lujo o edición especial navideña",
  p13_ninguna  = "Bajo ninguna condición pagaría más de lo que tengo presupuestado"
)
for (v in names(opciones_p13)) {
  datos[[v]] <- as.integer(str_detect(datos$p13_condicion_pagar_mas, fixed(opciones_p13[[v]])))
}
datos$p13_n_opciones <- rowSums(datos[, names(opciones_p13)])
# Control: cada respuesta se reconstruye exactamente a partir de sus opciones
reconstruida <- apply(datos[, names(opciones_p13)], 1,
                      function(f) paste(opciones_p13[f == 1], collapse = ", "))
stopifnot(identical(reconstruida, datos$p13_condicion_pagar_mas),
          all(datos$p13_n_opciones %in% 1:2),
          all(datos$p13_ninguna == 0 | datos$p13_n_opciones == 1))

# -----------------------------------------------------------------------------
# 5. Base depurada con factores + variables derivadas
# -----------------------------------------------------------------------------
depurada <- datos %>%
  mutate(id = row_number(), .before = 1) %>%
  mutate(across(all_of(setdiff(names(niveles), ordinales)),
                ~ factor(.x, levels = niveles[[cur_column()]]))) %>%
  mutate(across(all_of(ordinales),
                ~ factor(.x, levels = niveles[[cur_column()]], ordered = TRUE))) %>%
  mutate(across(all_of(likert), as.integer)) %>%
  mutate(
    # Ítem 2.5 redactado en sentido inverso: 6 - x
    p2_5_inv = 6L - p2_5_reemplazable,
    # Edad agrupada para pruebas (65-75 tiene pocos casos)
    edad_3g = factor(case_when(edad == "20 a 34 años" ~ "20 a 34 años",
                               edad == "35 a 49 años" ~ "35 a 49 años",
                               TRUE ~ "50 a 75 años"),
                     levels = c("20 a 34 años", "35 a 49 años", "50 a 75 años"),
                     ordered = TRUE),
    # Marca agrupada para pruebas (Tacama, Freixenet y Chandon son poco frecuentes)
    p5_marca_g = factor(case_when(
      p5_marca %in% c("Tacama", "Freixenet", "Chandon") ~ "Otras marcas",
      p5_marca == "No tengo una marca fija; elijo según el precio o la oferta disponible en ese momento" ~ "Sin marca fija",
      TRUE ~ as.character(p5_marca)),
      levels = c("Riccadonna", "Santiago Queirolo (Espumante / Primado)",
                 "Tabernero (Especial / Vittoria)", "Otras marcas", "Sin marca fija"))
  )

saveRDS(depurada, file.path(dir_clean, "encuesta_champagne_depurada.rds"))
write_excel_csv(depurada %>% mutate(marca_temporal = format(marca_temporal, "%d/%m/%Y %H:%M:%S")),
          file.path(dir_clean, "encuesta_champagne_depurada.csv"), na = "")

# -----------------------------------------------------------------------------
# 6. Base codificada (códigos numéricos) y libro de códigos
# -----------------------------------------------------------------------------
vars_cat <- c(names(niveles), "edad_3g", "p5_marca_g")
codificada <- depurada %>%
  select(-p13_condicion_pagar_mas) %>%
  mutate(across(all_of(vars_cat), as.integer),
         marca_temporal = format(marca_temporal, "%d/%m/%Y %H:%M:%S"))
write_excel_csv(codificada, file.path(dir_clean, "encuesta_champagne_codificada.csv"), na = "")

etiq_preg <- setNames(c(preguntas_originales[-1]), nombres[-1])
libro <- bind_rows(
  tibble(variable = "id", pregunta = "Identificador del registro en la base depurada",
         tipo = "Identificador", codigo = NA_character_, etiqueta = NA_character_),
  tibble(variable = "fila_original", pregunta = "Fila del registro en el CSV original",
         tipo = "Identificador", codigo = NA_character_, etiqueta = NA_character_),
  tibble(variable = "marca_temporal", pregunta = "Marca temporal de Google Forms",
         tipo = "Fecha y hora", codigo = NA_character_, etiqueta = NA_character_),
  map_dfr(vars_cat, function(v) {
    lv <- levels(depurada[[v]])
    tibble(variable = v,
           pregunta = if (v %in% names(etiq_preg)) etiq_preg[[v]] else
             c(edad_3g = "Edad agrupada en 3 rangos (derivada de 'edad')",
               p5_marca_g = "Marca agrupada (derivada de 'p5_marca')")[[v]],
           tipo = if (v %in% c(ordinales, "edad_3g")) "Categórica ordinal" else "Categórica nominal",
           codigo = as.character(seq_along(lv)), etiqueta = lv)
  }),
  map_dfr(likert, function(v) tibble(
    variable = v, pregunta = etiq_preg[[v]], tipo = "Ordinal (Likert 1-5)",
    codigo = as.character(1:5),
    etiqueta = if (startsWith(v, "p2"))
      c("Totalmente en desacuerdo", "En desacuerdo", "Ni de acuerdo ni en desacuerdo",
        "De acuerdo", "Totalmente de acuerdo") else
      c("Nada importante", "Poco importante", "Moderadamente importante",
        "Importante", "Muy importante"))),
  tibble(variable = "p2_5_inv",
         pregunta = "Ítem 2.5 invertido (6 - p2_5_reemplazable): mayor valor = la bebida es MENOS reemplazable",
         tipo = "Ordinal (Likert 1-5)", codigo = NA_character_, etiqueta = NA_character_),
  map_dfr(names(opciones_p13), function(v) tibble(
    variable = v, pregunta = paste0("P13 (respuesta múltiple): ", opciones_p13[[v]]),
    tipo = "Dicotómica", codigo = c("0", "1"), etiqueta = c("No marcó", "Marcó"))),
  tibble(variable = "p13_n_opciones", pregunta = "P13: número de opciones marcadas (1 o 2)",
         tipo = "Discreta", codigo = NA_character_, etiqueta = NA_character_)
) %>%
  mutate(orden = match(variable, names(codificada))) %>%
  arrange(orden, as.integer(codigo)) %>% select(-orden)
write_excel_csv(libro, "Data/libro_codigos.csv", na = "")

cat("Listo. Archivos escritos en", dir_clean, "y Data/libro_codigos.csv\n")
