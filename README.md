# Estudio de Mercado: Champán en Navidad (Perú)

Proyecto del curso de **Investigación de Mercados (2026-II)** de la **Universidad Nacional Agraria La Molina (UNALM)**. El estudio analiza las percepciones, criterios de elección y hábitos de compra de champán o bebidas espumosas para la cena de Nochebuena en la **Zona 8 de Lima** (Surquillo, Barranco, Chorrillos y San Juan de Miraflores), dirigido a anfitriones de **20 a 75 años** de los **NSE B y C**.

* **Docente:** Mg. Viernes Rosazza
* **Integrantes:**
  * Luis Alberto Huamayalli Soto
  * Jonnathan Jesús Pedraza Laboriano
  * Brian Eduardo Tay Saccaco
  * Leonardo Ccorahua Madera
* **Grupo:** Los Galácticos

---

## Estado del proyecto

| Etapa | Estado | Descripción breve |
| :--- | :--- | :--- |
| **1. Investigación Cualitativa** | Completada | Trabajo de campo (3 focus groups y 4 entrevistas), transcripciones limpias, análisis de texto en R, informe parcial y presentación final. |
| **2. Investigación Cuantitativa** | En desarrollo | Encuesta online (n = 279 válidas), base depurada y codificada, libro de códigos, informe en R Markdown con EDA y pruebas estadísticas. Pendiente: presentación final. |

---

## Estructura del repositorio

```text
IM_Christmas_Champagne/
├── cualitativo/
│   ├── presentacion/
│   │   ├── logo.png
│   │   └── presentacion_chanpagne.html
│   ├── text_mining/
│   │   ├── 1_consideraciones/
│   │   ├── EP1(50 a 59).txt ... EP4(65-75 años).txt
│   │   ├── FG1 20-29.txt ... FG3 40-49.txt
│   │   └── text_mining_sentiment_analysis.R
│   ├── videos/
│   │   ├── EP1(50 a 59).txt ... EP4(65-75 años).txt
│   │   ├── FG1 20-29.txt ... FG3 40-49.txt
│   │   └── nota.txt
│   └── Trabajo_parcial_informe.docx
│
└── cuantitativo/
    ├── Indicaciones de Investigación Cuantitativa.md
    ├── Data/
    │   ├── Champagne_Cuestionario.docx       # cuestionario aplicado (Google Forms)
    │   ├── encuesta_champagne.csv            # base ORIGINAL (sin modificar)
    │   ├── libro_codigos.csv
    │   └── clean/
    │       ├── encuesta_champagne_depurada.csv / .rds
    │       ├── encuesta_champagne_codificada.csv
    │       └── registro_duplicados.csv
    ├── analisis/
    │   ├── 01_depuracion.R                   # depuración y codificación
    │   └── funciones.R                       # funciones de tablas, gráficos y pruebas
    ├── informe/
    │   ├── informe_cuantitativo.Rmd          # informe final (salida PDF)
    │   ├── informe_cuantitativo.pdf
    │   ├── portada.tex / portada_body.tex    # carátula en LaTeX
    │   ├── preambulo.tex
    │   └── logo.png
    └── presentacion/
        └── presentacion_cuanti.html
```

---

## Detalle por etapa

### 1. Investigación Cualitativa (`cualitativo/`) — Completada

Estudio exploratorio realizado en octubre de 2026 (modalidad virtual) con **17 participantes** en total, enfocado en tres ejes: significado del brindis, atributos de elección y hábitos de compra.

* **Trabajo de campo y transcripciones (`videos/` y `text_mining/`):**
  * **3 Focus Groups (13 participantes):** `FG1` (20–29 años), `FG2` (30–39 años) y `FG3` (40–49 años).
  * **4 Entrevistas a Profundidad:** `EP1` (50–59 años) y `EP2`–`EP4` (60–75 años).
  * *Nota de privacidad:* por acuerdos de confidencialidad y anonimato con los participantes, los videos originales no se incluyen en el repositorio; únicamente se comparten las transcripciones limpias (ver `cualitativo/videos/nota.txt`).
* **Minería de texto y análisis de sentimientos (`text_mining/text_mining_sentiment_analysis.R`):**
  * Script en **R** (`tidyverse`, `tidytext`, `tm`, `syuzhet`, `widyr`, `naivebayes`, `caret`) que procesa las 7 transcripciones por bloque temático, calcula frecuencias, emociones (léxico NRC), co-ocurrencias de atributos y entrena un clasificador Naive Bayes para contrastar expresiones festivas frente a señales de cautela en la compra.
* **Entregables:**
  * `Trabajo_parcial_informe.docx`: informe completo de resultados cualitativos.
  * `presentacion/presentacion_chanpagne.html`: presentación interactiva de hallazgos, conclusiones y recomendaciones comerciales.

### 2. Investigación Cuantitativa (`cuantitativo/`) — En desarrollo

Etapa orientada a dimensionar y validar estadísticamente los hallazgos cualitativos.

* **Trabajo de campo:** encuesta online autoadministrada en Google Forms ("Estudio de Compra de Champán y Bebidas Espumosas en Nochebuena"), difundida por los integrantes en redes sociales del 24 al 30 de noviembre de 2026. Muestreo no probabilístico por conveniencia y bola de nieve. Instrumento aprobado por la docente.
* **Datos (`Data/`):** se recibieron 294 respuestas; se eliminaron 15 duplicados por error de registro y quedaron **279 encuestas válidas**. La base original se conserva sin cambios y la depurada, la codificada y el libro de códigos se generan con `analisis/01_depuracion.R`.
* **Análisis (`informe/informe_cuantitativo.Rmd`):** EDA (calidad de datos, perfil, distribución de ítems Likert, correlaciones y fiabilidad) y pruebas según el tipo de variable: chi-cuadrado o Fisher por Monte Carlo, Kruskal-Wallis con Dunn, Friedman con Wilcoxon pareado, tau-b de Kendall, Q de Cochran con McNemar, con corrección de Holm y tamaños del efecto.
* **Entregables:** informe en PDF (`informe/`) y presentación (`presentacion/`, pendiente).

---

## Cómo usar este repositorio

* **Ejecutar el análisis de texto (R):** abrir `cualitativo/text_mining/text_mining_sentiment_analysis.R` en RStudio o ejecutar desde `cualitativo/text_mining/`. El script instala/carga automáticamente los paquetes necesarios mediante `pacman`.
* **Generar el informe cuantitativo (R):** abrir RStudio con el directorio de trabajo en `cuantitativo/`, ejecutar `analisis/01_depuracion.R` y luego abrir `informe/informe_cuantitativo.Rmd` y presionar **Knit**. Requiere una distribución LaTeX (por ejemplo, `tinytex::install_tinytex()`).
* **Ver presentaciones:** abrir cualquiera de los archivos `.html` directamente en un navegador web moderno.
