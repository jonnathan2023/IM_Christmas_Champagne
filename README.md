# Estudio de Mercado: Champán en Navidad (Perú)

Proyecto del curso de **Investigación de Mercados (2026-II)** de la **Universidad Nacional Agraria La Molina (UNALM)**. El estudio analiza las percepciones, criterios de elección y hábitos de compra de champán o bebidas espumosas para la cena de Nochebuena en la **Zona 8 de Lima** (Surquillo, Barranco, Chorrillos y San Juan de Miraflores), dirigido a anfitriones de **20 a 75 años** de los **NSE B y C**.

* **Docente:** Mg. Viernes Rosazza
* **Integrantes:**
  * Luis Huamayalli
  * Jonnathan Pedraza
  * Brian Tay
  * Leonardo Ccorahua

---

## Estado del proyecto

| Etapa | Estado | Descripción breve |
| :--- | :--- | :--- |
| **1. Investigación Cualitativa** | Completada | Trabajo de campo (3 focus groups y 4 entrevistas), transcripciones limpias, análisis de texto en R, informe parcial y presentación final. |
| **2. Investigación Cuantitativa** | En desarrollo | Cuestionario estructurado y base de datos recopilada disponibles; procesamiento estadístico y presentación en curso. |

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
    ├── Data/
    │   ├── Champagne_Cuestionario.docx
    │   └── encuesta_champagne.csv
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

* **Instrumento y datos (`Data/`):**
  * `Champagne_Cuestionario.docx`: instrumento de recolección aplicado.
  * `encuesta_champagne.csv`: base de datos con las respuestas recopiladas.
* **Entregables (`presentacion/`):**
  * `presentacion_cuanti.html`: presentación en desarrollo (pendiente de incorporar el análisis estadístico final).

---

## Cómo usar este repositorio

* **Ejecutar el análisis de texto (R):** abrir `cualitativo/text_mining/text_mining_sentiment_analysis.R` en RStudio o ejecutar desde `cualitativo/text_mining/`. El script instala/carga automáticamente los paquetes necesarios mediante `pacman`.
* **Ver presentaciones:** abrir cualquiera de los archivos `.html` directamente en un navegador web moderno.
