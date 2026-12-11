# Predicción *Ex-Ante* e Interpretabilidad de la Orientación al Mercado Agrícola en el Perú: Evidencia de la ENA (2015–2025)

**Autores:** Anderson Brian Flores Suaña · Harrison Capia Tintaya · Danny Christian Lopez Pajsi\
**Afiliación:** Facultad de Ingeniería Estadística e Informática (FINESI), Universidad Nacional del Altiplano de Puno, Perú\
**Stack reproducible:** `R 4.6.1` · `renv` · `targets` (57 objetivos) · `DuckDB` · `LightGBM` · `XGBoost` · `ElasticNet` · `TreeSHAP (shapviz)` · `Quarto` · `Shiny (bslib)` · `testthat`

### Enlaces del Proyecto

* **Dashboard Interactivo Shiny (en vivo):** [https://anderson-fs-ena-peru-orientacion-mercado.share.connect.posit.cloud](https://www.google.com/search?q=https%3A%2F%2Fanderson-fs-ena-peru-orientacion-mercado.share.connect.posit.cloud)
* **Informe Técnico Reproducible (Quarto HTML en vivo):** [https://andersonfloress.github.io/ena-peru-orientacion-mercado/informe/](https://www.google.com/search?q=https%3A%2F%2Fandersonfloress.github.io%2Fena-peru-orientacion-mercado%2Finforme%2F)
* **Repositorio de Código Fuente (GitHub):** <https://github.com/andersonfloress/ena-peru-orientacion-mercado>
* **Microdatos Oficiales ENA (Fuente INEI):** <https://proyectos.inei.gob.pe/microdatos/>

---

## 1. Resumen del Estudio

Este repositorio contiene el flujo íntegro, auditable y reproducible del estudio científico sobre predicción *ex-ante* (antes de la cosecha) e interpretabilidad de la orientación al mercado agrícola (`ORIENTACION_MERCADO`) en el Perú, utilizando diez campañas de la **Encuesta Nacional Agropecuaria (ENA)** del INEI (**2015–2019 y 2021–2025**; el operativo 2020 no se realizó por la emergencia sanitaria).

* **Población de estudio:** `1,218,953` registros de cultivos cosechados pertenecientes a `272,494` Unidades Agropecuarias (UAs) conducidas por personas naturales (`CODIGO = 1`) con superficie agrícola `C09 <= 50 ha` (pequeña y mediana agricultura).
* **Diseño anti-fuga y evaluación temporal estricta:**
  * **Train (2015–2023):** `908,182` cultivos (`204,770` UAs) — validación cruzada temporal *rolling* por bloques de UPM.
  * **Valid (2024):** `158,988` cultivos (`33,612` UAs; `8,720` UPMs) — calibración probabilística ponderada (Platt) y selección de umbrales.
  * **Test (2025):** `151,783` cultivos (`34,112` UAs; `8,778` UPMs) — evaluación final sellada con intervalos de confianza al 95 % mediante *bootstrap* por conglomerados UPM (`B = 1,000`).
  * **Sensibilidad post-marco (2023 → 2024 → 2025):** entrenamiento exclusivo sobre el nuevo marco de áreas MIDAGRI 2023 (`111,788` cultivos; `26,515` UAs).
* **Resolución del cambio de marco muestral (2023):** ante la inflación extrema de pesos de expansión en 2023 (`deff_kish = 16.84`), se entrena sin pesos y se recalibran las probabilidades ponderadas con regresión logística de Platt en `Valid 2024`.

### Resultados Principales en *Test 2025* (Ponderados por Factor de Expansión)

| Escenario | Modelo | ROC-AUC \[IC 95 %\] | PR-AUC | Log-Loss | Brier | ECE-10 | F1 |
| :--- | :--- | :---: | :---: | :---: | :---: | :---: | :---: |
| **Ex-Ante (24 vars)** | **LightGBM** | **0.8461** \[0.8347, 0.8584\] | **0.8273** | **0.4736** | **0.1557** | **1.39 %** | **0.7263** |
| **Ex-Ante (24 vars)** | XGBoost | 0.8455 \[0.8342, 0.8576\] | 0.8272 | 0.4740 | 0.1558 | 1.56 % | 0.7234 |
| **Ex-Ante (24 vars)** | ElasticNet | 0.8055 \[0.7927, 0.8188\] | 0.7888 | 0.5229 | 0.1738 | 3.88 % | 0.6967 |
| **Completo (28 vars)** | **XGBoost** | **0.9000** \[0.8909, 0.9103\] | **0.8912** | **0.3880** | **0.1230** | **0.93 %** | **0.7951** |
| **Completo (28 vars)** | LightGBM | 0.8997 \[0.8904, 0.9098\] | 0.8911 | 0.3882 | 0.1231 | 1.13 % | 0.7944 |
| **Completo (28 vars)** | ElasticNet | 0.8156 \[0.8039, 0.8280\] | 0.7960 | 0.5140 | 0.1701 | 2.61 % | 0.7001 |

**Hallazgo central (*TreeSHAP*):** la orientación al mercado *ex-ante* está dominada por las prácticas tecnológicas a nivel de cultivo (uso de plaguicidas, fertilizantes, tipo de cultivo permanente/transitorio y riego) y la geografía subnacional, mientras que el acceso aislado a servicios institucionales (capacitación, asistencia técnica, asociatividad o seguro) aporta `< 0.6 %` de importancia marginal. Los valores *TreeSHAP* se interpretan estrictamente en sentido predictivo/asociativo, no causal.

---

## 2. Entregables del Proyecto

1. **Artículo científico en formato IEEE (`paper/`):** fuente reproducible en Quarto (`paper/paper.qmd`) con 35 referencias verificadas (`paper/refs.bib`) y estilo bibliográfico IEEE (`paper/ieee.csl`).
2. **Informe técnico reproducible (`informe/`):** fuente Quarto (`informe/informe_reproducible.qmd`) y reporte HTML autocontenido (`informe/index.html`, publicado en [GitHub Pages](https://www.google.com/search?q=https%3A%2F%2Fandersonfloress.github.io%2Fena-peru-orientacion-mercado%2Finforme%2F)) con tablas interactivas, figuras embebidas y auditoría completa de `renv` y `targets`, listo para abrir en cualquier navegador sin ejecutar R.
3. **Dashboard interactivo Shiny (`app/`):** aplicación autocontenida (`< 5 MB`) publicada en [Posit Connect Cloud](https://www.google.com/search?q=https%3A%2F%2Fanderson-fs-ena-peru-orientacion-mercado.share.connect.posit.cloud) con cinco módulos (*Mapa y EDA*, *Modelos (Test 2025)*, *TreeSHAP*, *Simulador Ex-Ante* en vivo con `LightGBM + Platt + TreeSHAP` y *Datos y Acerca*).

---

## 3. Arquitectura del Repositorio

```text
.
├── _targets.R                  # Orquestador maestro reproducible (57 objetivos, semilla = 42)
├── renv.lock                   # Versiones congeladas de R 4.6.1 y paquetes CRAN
├── .Rprofile                   # Activación automática del entorno renv
├── .lintr                      # Reglas de estilo y calidad estática de código R
├── config/                     # Configuración declarativa del estudio
│   ├── config.yml              # Rutas, límites DuckDB, particiones y criterios F1–F6
│   ├── columnas_ingesta.yml    # Esquema de 79 columnas armonizadas
│   ├── variables.yml           # Definición de los 28 predictores (24 ex-ante + 4 post-cosecha)
│   ├── calidad.yml             # Reglas de validación y control de valores extremos
│   └── ipc_peru_2015_2025.csv  # Deflactor oficial IPC Nacional INEI (base dic. 2021)
├── sql/                        # Armonización relacional modular en DuckDB (01 a 08)
├── R/                          # Pipeline modular y preparación del dashboard
│   ├── utils_io.R              # Conexiones DuckDB/Parquet, lectura YAML y límites de RAM
│   ├── utils_validacion.R      # Contratos de calidad de datos (checkmate y pointblank)
│   ├── utils_armonizacion.R    # Uniones por llave UA y ejecución de scripts SQL
│   ├── utils_viz.R             # Paleta daltónico-segura y tema gráfico unificado
│   ├── 10_ingesta.R            # Ingesta optimizada de CSV/GZIP crudos a DuckDB
│   ├── 11_armonizar.R          # Armonización interanual 2015–2025 vía DuckDB/SQL
│   ├── 12_poblacion.R          # Filtros de población F1–F6 (CODIGO = 1, C09 <= 50 ha)
│   ├── 13_calidad_produccion.R # Reglas de calidad en producción y rendimientos
│   ├── 14_deflactar_ipc.R      # Deflación a soles reales de P1001_A mediante IPC INEI
│   ├── 20_particion.R          # Partición temporal Train/Valid/Test + folds rolling UPM
│   ├── 30_eda.R                # Estadística descriptiva ponderada (paquete survey)
│   ├── 31_eda_figuras.R        # Figuras exploratorias de la serie 2015–2023
│   ├── 40_modelos.R            # Definición de matrices, métricas ponderadas y Platt
│   ├── 41_tuning.R             # Búsqueda de hiperparámetros (LightGBM, XGBoost, ElasticNet)
│   ├── 42_evaluacion.R         # Evaluación sellada Test 2025 + bootstrap UPM (B = 1,000)
│   ├── 43_sensibilidad.R       # Análisis de sensibilidad post-cambio de marco (Train 2023)
│   ├── 50_shap.R               # Cálculo TreeSHAP global, regional y local (shapviz)
│   ├── 51_shap_figuras.R       # Gráficos de interpretabilidad TreeSHAP
│   ├── 60_figuras.R            # Figuras finales IEEE 300 DPI y evaluación por subgrupos
│   └── 70_preparar_datos_shiny.R # Exportación liviana (< 5 MB) para app/data/
├── tests/testthat/             # 15 suites de pruebas unitarias e integración (472 aserciones)
├── docs/                       # Metadatos normativos requeridos por el pipeline
│   ├── diccionario_variables.csv
│   └── trazabilidad.csv
├── paper/                      # Manuscrito IEEE reproducible en Quarto
│   ├── paper.qmd
│   ├── refs.bib                # 35 referencias bibliográficas verificadas
│   └── ieee.csl                # Estilo de citación IEEE
├── informe/                    # Informe técnico reproducible (publicado en GitHub Pages)
│   ├── informe_reproducible.qmd
│   └── index.html
├── app/                        # Dashboard Shiny autocontenido para Posit Connect Cloud
│   ├── app.R
│   ├── manifest.json
│   ├── README.md
│   └── data/                   # Agregados verificados + modelo LightGBM ex-ante (< 5 MB)
├── data/                       # Estructura preservada (.gitkeep); microdatos excluidos de Git
├── models/                     # Modelos completos serializados (excluidos de Git)
└── results/                    # Tablas y figuras generadas por targets (excluidas de Git)
```

---

## 4. Guía de Reproducibilidad Paso a Paso

### Requisitos previos

* **R:** `4.6.1` (recomendado usar **Positron**, **VS Code** con extensión de R o **RStudio**).
* **Quarto CLI:** `>= 1.5` (solo necesario si deseas recompilar `paper/paper.qmd` o `informe/informe_reproducible.qmd`).
* **Recursos recomendados para reentrenar todo el pipeline:** 16 GB de RAM y CPU multinúcleo (DuckDB está limitado a `3 GB` y `4` hilos en `config/config.yml`).

> **Nota rápida:** Si solo deseas **explorar el informe HTML** o **ejecutar el dashboard Shiny**, **no necesitas** descargar los microdatos crudos del INEI ni ejecutar el pipeline completo. Salta directamente a la [Sección 5](#5-ejecuci%C3%B3n-y-despliegue-del-dashboard-shiny).

### Paso 1. Clonar el repositorio y restaurar el entorno R

```bash
git clone https://github.com/andersonfloress/ena-peru-orientacion-mercado.git
cd ena-peru-orientacion-mercado
```

Desde una consola de **R** en la raíz del proyecto (Positron / VS Code / RStudio):

```r
install.packages("renv") # solo si no está instalado
renv::restore()
```

### Paso 2. Colocar los microdatos oficiales del INEI

Por tamaño (`> 12 GB` sin comprimir) y buenas prácticas de control de versiones, los microdatos crudos están excluidos en `.gitignore`. Descarga los módulos oficiales de la **Encuesta Nacional Agropecuaria (ENA 2015–2025)** desde el [portal de microdatos del INEI](https://proyectos.inei.gob.pe/microdatos/) y coloca los consolidados requeridos por `config/config.yml` en `data/raw/`:

* `data/raw/ENA_2014_2024.csv`
* `data/raw/ENA_2025_consolidado.csv` (admitido también comprimido en GZIP con extensión `.csv`)

### Paso 3. Ejecutar el pipeline completo y validar pruebas

```r
# Ejecutar los 57 objetivos del pipeline reproducible (ingesta -> figuras IEEE)
targets::tar_make()

# Verificar estado de objetivos
targets::tar_meta(fields = c(name, seconds, error))

# Ejecutar la suite completa de pruebas unitarias e integración
testthat::test_dir("tests/testthat")
```

Para regenerar los archivos livianos del dashboard tras una nueva ejecución del pipeline:

```r
source("R/70_preparar_datos_shiny.R")
```

### Paso 4. Recompilar el Informe Técnico y el Artículo IEEE con Quarto

```bash
# Recompilar el informe técnico autocontenido en HTML
quarto render informe/informe_reproducible.qmd

# Recompilar el manuscrito IEEE en Word (.docx)
# Nota: requiere contar con results/ generados por targets::tar_make() y la plantilla
# Word de referencia paper/ieee_ref_quarto.docx (o compilar omitiendo reference-doc)
quarto render paper/paper.qmd
```

---

## 5. Ejecución y Despliegue del Dashboard Shiny

La carpeta `app/` es **completamente autocontenida** (`< 5 MB`) y funciona directamente tras clonar el repositorio sin recalcular ningún modelo.

### Ejecución local

```r
shiny::runApp("app")
```

### Publicación gratuita en Posit Connect Cloud (desde GitHub)

1. Inicia sesión con tu cuenta de GitHub en [connect.posit.cloud](https://www.google.com/search?q=https%3A%2F%2Fconnect.posit.cloud).
2. Selecciona **Publish → Shiny**.
3. Elige este repositorio y selecciona como documento principal **`app/app.R`**.
4. Posit Connect Cloud leerá automáticamente `app/manifest.json` y `app/data/` para desplegar el dashboard interactivo con el simulador *ex-ante* en vivo.

Más detalles técnicos del aplicativo en [app/README.md](https://www.google.com/search?q=app%2FREADME.md).

---

## 6. Política de Control de Versiones y Reproducibilidad

* **Semilla global determinística:** `42` (definida en `config/config.yml` para particiones, *bootstrap* por conglomerados UPM, entrenamiento GBDT y submuestreo *TreeSHAP*).
* **Exclusiones intencionales (`.gitignore`):** `data/raw/*`, `data/processed/*`, `models/*`, `results/*`, `_targets/`, `renv/library/`, bases `*.duckdb`, `*.parquet`, `*.rds` (con excepción explícita de `app/data/**`) y salidas `*.docx`/`*.pdf`/`*.html` (con excepción explícita de `informe/index.html`).

---

## 7. Citación

Si utilizas este código, metodología o dashboard en una investigación o trabajo académico, por favor cita:

```bibtex
@misc{flores2026ena_mercado,
  author       = {Flores Suaña, Anderson Brian and Capia Tintaya, Harrison and Lopez Pajsi, Danny Christian},
  title        = {Predicción Ex-Ante e Interpretabilidad de la Orientación al Mercado Agrícola en el Perú: Evidencia de la ENA (2015--2025) con Gradient Boosting y TreeSHAP},
  year         = {2026},
  institution  = {Facultad de Ingeniería Estadística e Informática, Universidad Nacional del Altiplano de Puno}
}
```
