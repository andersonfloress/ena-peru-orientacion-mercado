# Dashboard Interactivo Shiny — ENA Perú 2015-2025 (Orientación al Mercado Agrícola)
# Autores: A. B. Flores Suaña, H. Capia Tintaya (FINESI — UNA Puno)
# Autocontenido (< 5 MB en app/data) y listo para publicar en Posit Connect Cloud.

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(plotly)
  library(reactable)
  library(lightgbm)
  library(jsonlite)
})

# --- 1. Carga única de datos livianos y modelo real LightGBM Ex-Ante ---
leer_csv <- function(nombre) {
  utils::read.csv(file.path("data", nombre), stringsAsFactors = FALSE, fileEncoding = "UTF-8")
}

d_casc <- leer_csv("cascada_poblacion.csv")
d_ipc <- leer_csv("resumen_deflacion_p1001a.csv")
d_eda1 <- leer_csv("30_tabla1_perfil_ponderado.csv")
d_serie <- leer_csv("30_tabla2_serie_temporal.csv")
d_geo <- leer_csv("30_tabla3_geografia.csv")
d_top15 <- leer_csv("30_tabla4_top15_cultivos.csv")
d_test <- leer_csv("42_tabla_metricas_test2025.csv")
d_cmp <- leer_csv("42_tabla_comparaciones_pareadas.csv")
d_dec <- leer_csv("42_tabla_calibracion_deciles.csv")
d_sens <- leer_csv("43_tabla_sensibilidad_2023.csv")
d_del <- leer_csv("43_tabla_delta_sens_vs_principal.csv")
d_roc <- leer_csv("roc_curvas_test2025.csv")
d_sh_ea <- leer_csv("50_tabla_shap_global_ex_ante.csv")
d_sh_co <- leer_csv("50_tabla_shap_global_completo.csv")
d_sh_rg <- leer_csv("50_tabla_shap_por_region_ex_ante.csv")
d_sh_loc <- leer_csv("50_tabla_shap_casos_locales.csv")
d_sub <- leer_csv("60_tabla_subgrupos_test2025.csv")
d_topk <- leer_csv("61_tabla_topk_test2025.csv")

geojson_pe <- jsonlite::read_json(
  "data/peru_departamental_simple.geojson",
  simplifyVector = FALSE
)
lgb_mod <- lightgbm::lgb.load("data/lgb_ex_ante_modelo.txt")
lgb_meta <- readRDS("data/lgb_ex_ante_meta.rds")

# Paleta agro-analítica moderna (verde bosque + esmeralda + azul + terracota)
pal <- c(
  bosque = "#1B4332", esmeralda = "#2D6A4F", mercado = "#009E73",
  primario = "#0072B2", secundario = "#D55E00", neutro = "#64748B"
)

fmt_n <- function(x) format(round(as.numeric(x)), big.mark = ",", scientific = FALSE, trim = TRUE)
fmt_p <- function(x, d = 1) sprintf(paste0("%.", d, "f%%"), 100 * as.numeric(x))

get_m <- function(df_m, esc, mod, met, col = "estimado") {
  df_m[[col]][df_m$escenario == esc & df_m$modelo == mod & df_m$metrica == met][1L]
}

# Barra de Plotly minimalista: solo permite descargar PNG (cero ruido visual)
cfg_plotly <- function(p) {
  plotly::config(
    p, displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "zoom2d", "pan2d", "select2d", "lasso2d", "zoomIn2d", "zoomOut2d",
      "autoScale2d", "resetScale2d", "hoverClosestCartesian",
      "hoverCompareCartesian", "toggleSpikelines",
      "zoomInGeo", "zoomOutGeo", "resetGeo", "hoverClosestGeo"
    )
  )
}

# Íconos SVG minimalistas (cero paquetes adicionales)
svg_ico <- function(tipo) {
  d_path <- switch(
    tipo,
    sprout = paste0(
      "M7 20h10M10 20c5.5-2.5.8-6.4 3-10M9.5 9.4c1.1.8 1.8 2.2 2.3 3.7",
      "-2 .4-3.5.4-4.8-.3-1.2-.6-2.3-1.9-3-4.2 2.8-.5 4.4 0 5.5.8z",
      "M14.1 6a7 7 0 0 0-1.1 4c1.9-.1 3.3-.6 4.3-1.4 1-1 1.6-2.3 1.7-4.6",
      "-2.7.1-4 1-4.9 2z"
    ),
    trend = "M3 17l6-6 4 4 8-8M14 7h7v7",
    target = "M12 2a10 10 0 1 0 10 10A10 10 0 0 0 12 2zm0 6a4 4 0 1 0 4 4 4 4 0 0 0-4-4z",
    layers = "M12 2L2 7l10 5 10-5-10-5zM2 17l10 5 10-5M2 12l10 5 10-5"
  )
  shiny::HTML(sprintf(
    paste0(
      '<svg xmlns="http://www.w3.org/2000/svg" width="26" height="26" ',
      'viewBox="0 0 24 24" fill="none" stroke="currentColor" ',
      'stroke-width="2" stroke-linecap="round" stroke-linejoin="round">',
      '<path d="%s"/></svg>'
    ),
    d_path
  ))
}

# Píldora de estado para tablas reactable
badge_cell <- function(val) {
  v <- as.character(val)
  cls <- if (grepl("^Sí|^OK", v)) {
    "pill-ok"
  } else if (grepl("^Sin dif|^Empate|^No", v)) {
    "pill-muted"
  } else {
    "pill-info"
  }
  shiny::span(class = paste("ena-pill", cls), v)
}

mk_react <- function(df, page_size = 10L, searchable = TRUE, columns = NULL,
                     row_style = NULL) {
  reactable::reactable(
    df, searchable = searchable, striped = TRUE, highlight = TRUE,
    bordered = TRUE, compact = TRUE, defaultPageSize = page_size,
    columns = columns, rowStyle = row_style,
    theme = reactable::reactableTheme(
      headerStyle = list(
        background = "#EEF4F0", color = "#1B4332", fontWeight = "700",
        fontSize = "0.82rem", borderBottom = "2px solid #D1E2D7"
      ),
      cellStyle = list(fontSize = "0.83rem", verticalAlign = "middle")
    )
  )
}

# Catálogo de departamentos (CCDD 01-25) con ranking nacional
dep_df <- d_geo[d_geo$nivel_geo == "CCDD", , drop = FALSE]
dep_df$codigo <- sprintf("%02d", as.integer(dep_df$codigo))
dep_df <- dep_df[order(-dep_df$prevalencia_pond), ]
dep_df$rank_nac <- seq_len(nrow(dep_df))
dep_ord <- dep_df[order(dep_df$nombre), ]
choices_ccdd <- stats::setNames(dep_ord$codigo, paste0(dep_ord$nombre, " (", dep_ord$codigo, ")"))
map_ccdd_nom <- stats::setNames(dep_df$nombre, dep_df$codigo)
map_ccdd_int <- stats::setNames(dep_df$nombre, as.character(as.integer(dep_df$codigo)))

etq_vars_ea <- stats::setNames(d_sh_ea$etiqueta, d_sh_ea$variable)
etq_mod <- c(lightgbm = "LightGBM", xgboost = "XGBoost", elasticnet = "ElasticNet")
etq_met <- c(
  roc_auc = "ROC-AUC", pr_auc = "PR-AUC", log_loss = "Log-Loss",
  brier = "Brier", f1 = "F1", ece_10 = "ECE-10"
)

fmt_modelo_comp <- function(x) {
  vapply(x, function(s) {
    p <- strsplit(s, "__", fixed = TRUE)[[1L]]
    if (length(p) != 2L) return(s)
    esc_s <- if (p[1L] == "ex_ante") "Ex-Ante" else "Completo"
    mod_s <- if (p[2L] %in% names(etq_mod)) etq_mod[[p[2L]]] else p[2L]
    paste0(esc_s, " — ", mod_s)
  }, character(1L), USE.NAMES = FALSE)
}

choices_si_no <- stats::setNames(c("1", "2"), c("Sí", "No"))

traducir_valor_inei <- function(var, val) {
  v <- trimws(as.character(val))
  if (is.na(v) || v == "" || v == "NA") return("Sin dato")
  if (var == "REGION") {
    reg_m <- c("1" = "Costa", "2" = "Sierra", "3" = "Selva")
    return(if (v %in% names(reg_m)) reg_m[[v]] else v)
  }
  if (var == "CCDD") {
    if (v %in% names(map_ccdd_nom)) return(map_ccdd_nom[[v]])
    if (v %in% names(map_ccdd_int)) return(map_ccdd_int[[v]])
    return(v)
  }
  if (var == "P204_TIPO") {
    p204_m <- c("1" = "Transitorio", "2" = "Perm. estacional", "3" = "Perm. continuo")
    return(if (v %in% names(p204_m)) p204_m[[v]] else v)
  }
  if (var == "P208") {
    p208_m <- c("1" = "Homogéneo", "2" = "Asociado", "3" = "Disperso", "4" = "Vergel")
    return(if (v %in% names(p208_m)) p208_m[[v]] else v)
  }
  if (var == "P212") return(if (v == "1") "Solo lluvia" else paste0("Fuente riego (", v, ")"))
  if (var == "P213") {
    riego_m <- c(
      "0" = "Secano / N.A.", "1" = "Gravedad", "2" = "Aspersión",
      "3" = "Goteo", "4" = "Exudación", "5" = "Microaspersión",
      "6" = "Otro riego", "7" = "Otro riego", "8" = "Otro riego"
    )
    return(if (v %in% names(riego_m)) riego_m[[v]] else paste0("Riego ", v))
  }
  if (var == "P1105") {
    edu_m <- c(
      "1" = "Sin nivel", "2" = "Inicial", "3" = "Primaria inc.", "4" = "Primaria comp.",
      "5" = "Secundaria inc.", "6" = "Secundaria comp.", "7" = "Sup. no univ. inc.",
      "8" = "Sup. no univ. comp.", "9" = "Sup. univ. inc.", "10" = "Sup. univ. comp."
    )
    return(if (v %in% names(edu_m)) edu_m[[v]] else v)
  }
  if (var == "P214") {
    p214_m <- c("0" = "No aplica", "1" = "Certificada", "2" = "No certificada")
    return(if (v %in% names(p214_m)) p214_m[[v]] else v)
  }
  if (var == "P111_1") return(if (v == "1") "Propia" else "No propia")
  if (var == "P1103") return(if (v == "1") "Hombre" else "Mujer")
  bin12 <- c("P236", "P238", "P240", "P301A_3", "P701", "P704", "P801", "P901", "P905")
  if (var %in% bin12) return(if (v == "1") "Sí" else "No")
  if (var == "P104_SUP_ha") return(paste0(v, " ha"))
  v
}

# Inferencia exacta LightGBM Ex-Ante + Platt + TreeSHAP para una fila simulada
predecir_simulador <- function(fila_df) {
  vi <- lgb_meta$vars_info
  lvs <- lgb_meta$niveles_cat
  m <- matrix(NA_real_, nrow = 1L, ncol = length(vi$vars))
  colnames(m) <- vi$vars
  for (v in vi$vars) {
    if (v %in% vi$cat_vars) {
      m[1L, v] <- as.numeric(match(as.character(fila_df[[v]]), lvs[[v]]))
    } else {
      m[1L, v] <- as.numeric(fila_df[[v]])
    }
  }
  p_raw <- as.numeric(stats::predict(lgb_mod, m))
  coefs <- lgb_meta$calibracion$coefs_platt
  lp <- stats::qlogis(min(max(p_raw, 1e-15), 1 - 1e-15))
  p_cal <- stats::plogis(unname(coefs[["(Intercept)"]]) + unname(coefs[["lp"]]) * lp)
  contrib <- as.numeric(stats::predict(lgb_mod, m, type = "contrib"))
  shap_v <- contrib[seq_along(vi$vars)]
  base_v <- contrib[length(vi$vars) + 1L]
  tab_sh <- data.frame(
    variable = vi$vars,
    etiqueta = unname(etq_vars_ea[vi$vars]),
    shap = shap_v,
    stringsAsFactors = FALSE
  )
  tab_sh <- tab_sh[order(-abs(tab_sh$shap)), ]
  list(
    p_raw = p_raw, p_cal = p_cal, umbral = lgb_meta$calibracion$umbral_f1,
    baseline = base_v, shap_df = tab_sh
  )
}

# KPIs estáticos verificados
tot_row <- d_casc[d_casc$ANIO == "TOTAL", ]
roc_lgb_ea <- get_m(d_test, "ex_ante", "lightgbm", "roc_auc")
ece_lgb_ea <- get_m(d_test, "ex_ante", "lightgbm", "ece_10")
roc_xgb_co <- get_m(d_test, "completo", "xgboost", "roc_auc")
ece_xgb_co <- get_m(d_test, "completo", "xgboost", "ece_10")

# Tabla curada del perfil descriptivo ponderado (Train 2015-2023)
armar_perfil_eda <- function(df) {
  specs <- list(
    list(v = "P240", c = "1", l = "Uso de plaguicidas (Sí)", m = "pct", b = "Ex-Ante"),
    list(v = "P238", c = "1", l = "Uso de fertilizantes (Sí)", m = "pct", b = "Ex-Ante"),
    list(v = "P208", c = "1", l = "Conducción homogénea", m = "pct", b = "Ex-Ante"),
    list(v = "P212", c = "1", l = "Solo lluvia / secano", m = "pct", b = "Ex-Ante"),
    list(v = "P214", c = "1", l = "Semilla certificada", m = "pct", b = "Ex-Ante"),
    list(v = "P236", c = "1", l = "Uso de abono orgánico", m = "pct", b = "Ex-Ante"),
    list(v = "P901", c = "1", l = "Crédito agrícola (12 meses)", m = "pct", b = "Ex-Ante"),
    list(v = "P701", c = "1", l = "Capacitación (3 años)", m = "pct", b = "Ex-Ante"),
    list(v = "P704", c = "1", l = "Asistencia técnica (3 años)", m = "pct", b = "Ex-Ante"),
    list(v = "P801", c = "1", l = "Asociatividad (UA)", m = "pct", b = "Ex-Ante"),
    list(v = "P707_1", c = "1", l = "Información de precios*", m = "pct", b = "Post-cosecha"),
    list(v = "P104_SUP_ha", c = NULL, l = "Superficie total UA, mediana (ha)",
         m = "num2", b = "Ex-Ante"),
    list(v = "NUM_PARCELAS", c = NULL, l = "Número de parcelas, mediana",
         m = "num0", b = "Ex-Ante"),
    list(v = "P217_SUP_ha", c = NULL, l = "Superficie cosechada, mediana (ha)*",
         m = "num2", b = "Post-cosecha"),
    list(v = "PRODUCCION_KG", c = NULL, l = "Producción, mediana (kg)*",
         m = "num0", b = "Post-cosecha"),
    list(v = "P1001A_TOTAL", c = NULL, l = "Gasto agrícola real, mediana (S/ dic. 21)*",
         m = "num0", b = "Post-cosecha")
  )
  rows <- lapply(specs, function(s) {
    sub <- df[df$variable == s$v, , drop = FALSE]
    if (!is.null(s$c)) sub <- sub[as.character(sub$categoria) == s$c, , drop = FALSE]
    r <- sub[1L, ]
    if (s$m == "pct") {
      vg <- fmt_p(r$est_global, 1)
      vm <- fmt_p(r$est_mercado, 1)
      va <- fmt_p(r$est_autoconsumo, 1)
      df_v <- sprintf("%+.1f p.p.", 100 * (r$est_mercado - r$est_autoconsumo))
      pm <- 100 * r$est_mercado
      pa <- 100 * r$est_autoconsumo
    } else if (s$m == "num2") {
      vg <- sprintf("%.2f", r$p50_global)
      vm <- sprintf("%.2f", r$p50_mercado)
      va <- sprintf("%.2f", r$p50_autoconsumo)
      df_v <- sprintf("%+.2f", r$p50_mercado - r$p50_autoconsumo)
      pm <- NA_real_
      pa <- NA_real_
    } else {
      vg <- fmt_n(r$p50_global)
      vm <- fmt_n(r$p50_mercado)
      va <- fmt_n(r$p50_autoconsumo)
      diff_n <- round(r$p50_mercado - r$p50_autoconsumo)
      df_v <- paste0(if (diff_n > 0) "+" else "", fmt_n(diff_n))
      pm <- NA_real_
      pa <- NA_real_
    }
    pv <- if (is.na(r$p_valor_diseno)) {
      "—"
    } else if (r$p_valor_diseno < 1e-4) {
      "< 0.0001"
    } else {
      sprintf("%.4f", r$p_valor_diseno)
    }
    data.frame(
      variable = s$v, etiqueta = s$l, bloque = s$b, tipo_m = s$m,
      global = vg, mercado = vm, autoconsumo = va, brecha = df_v,
      p_val = pv, pct_merc = pm, pct_auto = pa, stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}
d_perfil <- armar_perfil_eda(d_eda1)

# --- 2. CSS personalizado agro-moderno ---
css_app <- "
body { background-color: #F4F7F5 !important; }
.navbar {
  background-color: #1B4332 !important;
  box-shadow: 0 2px 8px rgba(15, 23, 42, 0.12);
}
.navbar-brand {
  color: #FFFFFF !important;
  font-weight: 700 !important;
  letter-spacing: -0.01em;
  white-space: nowrap;
}
.navbar .nav-link {
  color: rgba(255, 255, 255, 0.80) !important;
  font-weight: 500;
  white-space: nowrap;
  padding: 0.48rem 0.85rem !important;
  border-radius: 6px;
}
.navbar .nav-link:hover {
  color: #FFFFFF !important;
  background-color: rgba(255, 255, 255, 0.08);
}
.navbar .nav-link.active {
  color: #FFFFFF !important;
  font-weight: 700 !important;
  background-color: rgba(116, 198, 157, 0.22) !important;
  border-bottom: 3px solid #74C69D !important;
}
.card {
  border: 1px solid #E2ECE6 !important;
  border-radius: 12px !important;
  box-shadow: 0 2px 10px rgba(27, 67, 50, 0.04) !important;
}
.card-header {
  background-color: #FFFFFF !important;
  border-bottom: 1px solid #E8F0EB !important;
  font-weight: 700 !important;
  color: #1B4332 !important;
  font-size: 0.94rem;
}
.insight-bar {
  background: #EDF6F0;
  border-left: 4px solid #2D6A4F;
  border-radius: 8px;
  padding: 10px 14px;
  margin-bottom: 14px;
  font-size: 0.88rem;
  color: #1E293B;
}
.insight-bar strong { color: #1B4332; }
.depto-ficha {
  background: #F8FBF9;
  border: 1px solid #D5E5DC;
  border-radius: 10px;
  padding: 10px 14px;
  margin-top: 8px;
  font-size: 0.85rem;
}
.preset-grid {
  display: grid;
  grid-template-columns: repeat(3, 1fr);
  gap: 6px;
  margin-bottom: 10px;
}
.preset-grid .btn { font-size: 0.76rem; padding: 5px 4px; font-weight: 600; }
.ena-pill {
  display: inline-block;
  padding: 2px 9px;
  border-radius: 999px;
  font-size: 0.76rem;
  font-weight: 600;
}
.pill-ok { background: #DCFCE7; color: #166534; }
.pill-muted { background: #F1F5F9; color: #475569; }
.pill-info { background: #E0F2FE; color: #075985; }
.sim-diag {
  background: #F8FAFC;
  border-left: 4px solid #2D6A4F;
  border-radius: 8px;
  padding: 11px 14px;
  font-size: 0.87rem;
  color: #1E293B;
}
.sim-diag.warn { background: #FFF7ED; border-left-color: #D55E00; }
"

# --- 3. Interfaz de Usuario (5 pestañas en 1 sola fila limpia) ---
ui <- bslib::page_navbar(
  title = "ENA Perú 2015–2025",
  theme = bslib::bs_theme(
    version = 5, bootswatch = "flatly",
    primary = "#1B4332", secondary = "#2D6A4F",
    success = "#2D6A4F", warning = "#D55E00", info = "#0072B2",
    base_font = bslib::font_google("Inter")
  ),
  header = shiny::tags$head(shiny::tags$style(shiny::HTML(css_app))),
  fillable = FALSE,

  # ---- Pestaña 1: Mapa y EDA ----
  bslib::nav_panel(
    title = "Mapa y EDA",
    shiny::div(
      class = "insight-bar",
      shiny::strong("Qué muestra este panel (Train 2015–2023): "),
      "El 38.45 % de los cultivos se destina al mercado, con una marcada brecha territorial: ",
      "Costa (63.9 %) y Selva (56.1 %) duplican a la Sierra (30.1 %). En 2023, cambiar el marco ",
      "de CENAGRO a MIDAGRI elevó la varianza muestral (efecto de diseño Kish = 16.84)."
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      bslib::value_box(
        title = "Universo Armonizado (F6)",
        value = fmt_n(tot_row$filas_f6),
        paste0(fmt_n(tot_row$uas_f6), " UAs ≤ 50 ha (10 campañas)"),
        showcase = svg_ico("sprout"),
        theme = bslib::value_box_theme(bg = "#1B4332", fg = "#FFFFFF")
      ),
      bslib::value_box(
        title = "Mercado en Train (survey)",
        value = "38.45%",
        "Costa 63.9% · Selva 56.1% · Sierra 30.1%",
        showcase = svg_ico("trend"),
        theme = bslib::value_box_theme(bg = "#0072B2", fg = "#FFFFFF")
      ),
      bslib::value_box(
        title = "LightGBM Ex-Ante (Test 2025)",
        value = sprintf("%.4f", roc_lgb_ea),
        paste0("ROC-AUC ponderado · ECE-10: ", fmt_p(ece_lgb_ea, 2)),
        showcase = svg_ico("target"),
        theme = bslib::value_box_theme(bg = "#2D6A4F", fg = "#FFFFFF")
      ),
      bslib::value_box(
        title = "XGBoost Completo (Test 2025)",
        value = sprintf("%.4f", roc_xgb_co),
        paste0("28 variables · ECE-10: ", fmt_p(ece_xgb_co, 2)),
        showcase = svg_ico("layers"),
        theme = bslib::value_box_theme(bg = "#334155", fg = "#FFFFFF")
      )
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header(
          "Mapa del Perú: Orientación al Mercado por Departamento (clic para ficha)"
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::selectInput(
            "eda_reg_filtro", "Región modal:",
            choices = c("Todas las regiones" = "TODAS", "Costa", "Sierra", "Selva"),
            selected = "TODAS"
          ),
          shiny::selectInput(
            "eda_dep_sel", "Ficha departamental:",
            choices = choices_ccdd, selected = "21"
          )
        ),
        plotly::plotlyOutput("plt_mapa_peru", height = "420px"),
        shiny::uiOutput("eda_ficha_depto")
      ),
      bslib::card(
        bslib::card_header("Serie Temporal 2015–2023 y Top 15 Cultivos (Train)"),
        shiny::radioButtons(
          "eda_metrica_serie", NULL, inline = TRUE,
          choices = stats::setNames(
            c("prev", "deff"),
            c("Orientación al mercado (% + IC 95%)", "Efecto de diseño de Kish (deff)")
          ),
          selected = "prev"
        ),
        plotly::plotlyOutput("plt_serie_temporal", height = "235px"),
        shiny::hr(class = "my-2"),
        plotly::plotlyOutput("plt_top15_cultivos", height = "285px")
      )
    ),
    bslib::card(
      bslib::card_header(
        "Perfil Descriptivo Ponderado: Mercado vs. Autoconsumo (Train 2015–2023)"
      ),
      bslib::navset_card_tab(
        bslib::nav_panel(
          "Gráfico Comparativo (Prácticas Clave)",
          plotly::plotlyOutput("plt_perfil_eda", height = "340px")
        ),
        bslib::nav_panel(
          "Tabla Completa (Porcentajes y Medianas)",
          shiny::radioButtons(
            "eda_perfil_bloque", NULL, inline = TRUE,
            choices = c("Todas las variables" = "TODAS",
                        "Solo Ex-Ante" = "Ex-Ante",
                        "Solo Post-cosecha (*)" = "Post-cosecha"),
            selected = "TODAS"
          ),
          reactable::reactableOutput("tab_perfil_eda")
        )
      )
    )
  ),

  # ---- Pestaña 2: Modelos (Test 2025) ----
  bslib::nav_panel(
    title = "Modelos (Test 2025)",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        title = "Filtros de Evaluación",
        width = 265,
        shiny::selectInput(
          "mod_escenario", "Escenario de variables:",
          choices = c("Ambos escenarios" = "ambos", "Ex-Ante (24 vars)" = "ex_ante",
                      "Completo (28 vars)" = "completo"),
          selected = "ambos"
        ),
        shiny::radioButtons(
          "mod_bloque", "Bloque de entrenamiento:",
          choices = stats::setNames(
            c("principal", "sens_2023"),
            c("Principal (2015–2023)", "Sensibilidad (solo 2023 NSEGM)")
          ),
          selected = "principal"
        ),
        shiny::selectInput(
          "mod_cal_esc", "Calibración Platt (deciles):",
          choices = c("Ex-Ante (24 vars)" = "ex_ante", "Completo (28 vars)" = "completo"),
          selected = "ex_ante"
        ),
        shiny::hr(),
        shiny::p(
          class = "small text-muted",
          "Evaluación única fuera de tiempo sobre Test 2025 (151,783 cultivos; 8,778 UPMs). ",
          "IC 95 % por bootstrap emparejado de UPM (B = 1,000)."
        )
      ),
      shiny::div(
        class = "insight-bar",
        shiny::strong("Qué muestra este panel (Test 2025): "),
        "LightGBM (0.8461) y XGBoost (0.8455) no difieren significativamente y superan claramente al ",
        "modelo lineal ElasticNet (+0.0404 ROC-AUC en Ex-Ante; +0.0841 en Completo). La calibración ",
        "de Platt logra ECE-10 < 2 % (1.39 % en Ex-Ante y 0.93 % en Completo), y al priorizar el ",
        "20 % superior de cultivos predichos LightGBM Ex-Ante alcanza 91.2 % de precisión."
      ),
      bslib::layout_columns(
        col_widths = c(6, 6),
        bslib::card(
          bslib::card_header("Curvas ROC Ponderadas (Test 2025)"),
          plotly::plotlyOutput("plt_roc", height = "350px")
        ),
        bslib::card(
          bslib::card_header("Calibración Probabilística Platt por Deciles (Test 2025)"),
          plotly::plotlyOutput("plt_calibracion", height = "350px")
        )
      ),
      bslib::layout_columns(
        col_widths = c(6, 6),
        bslib::card(
          bslib::card_header("Sensibilidad al Cambio de Marco (2015–2023 vs. solo 2023)"),
          plotly::plotlyOutput("plt_sensibilidad", height = "330px")
        ),
        bslib::card(
          bslib::card_header("Desempeño por Subgrupos — LightGBM Ex-Ante (Test 2025)"),
          plotly::plotlyOutput("plt_subgrupos", height = "330px")
        )
      ),
      bslib::card(
        bslib::card_header("Métricas Ponderadas y Contrastes Pareados (Test 2025)"),
        bslib::navset_card_tab(
          bslib::nav_panel("Métricas Test 2025", reactable::reactableOutput("tab_metricas")),
          bslib::nav_panel("Focalización Top-k (PP 0121)", reactable::reactableOutput("tab_topk")),
          bslib::nav_panel("Contrastes Pareados UPM", reactable::reactableOutput("tab_pareadas")),
          bslib::nav_panel("Delta Sensibilidad 2023", reactable::reactableOutput("tab_delta_sens"))
        )
      )
    )
  ),

  # ---- Pestaña 3: TreeSHAP ----
  bslib::nav_panel(
    title = "TreeSHAP",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        title = "Opciones TreeSHAP",
        width = 265,
        shiny::radioButtons(
          "shap_esc", "Escenario LightGBM:",
          choices = c("Ex-Ante (24 vars)" = "ex_ante", "Completo (28 vars)" = "completo"),
          selected = "ex_ante"
        ),
        shiny::selectInput(
          "shap_nivel", "Filtrar nivel de variable:",
          choices = c("Todos" = "TODOS", "Cultivo", "UA", "Titular"),
          selected = "TODOS"
        ),
        shiny::sliderInput("shap_topk", "Número de variables:", min = 6, max = 24,
                           value = 12, step = 2),
        shiny::hr(),
        shiny::selectInput(
          "shap_caso_local", "Caso real de Test 2025 (Waterfall):",
          choices = stats::setNames(
            c("mercado", "autoconsumo"),
            c("Mercado — Granado en Arequipa (p = 85.0%)",
              "Autoconsumo — Rye Grass en Sierra (p = 15.0%)")
          ),
          selected = "mercado"
        ),
        shiny::p(
          class = "small text-muted",
          "TreeSHAP exacto en escala log-odds sobre todo Test 2025 (error aditivo < 1.2e-13). ",
          "Contribuciones estrictamente predictivas, no causales."
        )
      ),
      shiny::div(
        class = "insight-bar",
        shiny::strong("Qué muestra este panel (TreeSHAP): "),
        "El manejo del cultivo explica 59.4 % de la predicción antes de cosechar (plaguicidas, ",
        "tipo de cultivo, fertilizantes y conducción), seguido de la geografía (23.4 %). ",
        "En cambio, servicios aislados como asistencia técnica o capacitación aportan < 0.6 %."
      ),
      bslib::layout_columns(
        col_widths = c(6, 6),
        bslib::card(
          bslib::card_header("Importancia Global TreeSHAP Ponderada"),
          plotly::plotlyOutput("plt_shap_global", height = "380px")
        ),
        bslib::card(
          bslib::card_header("Heterogeneidad Regional (Costa vs. Sierra vs. Selva)"),
          plotly::plotlyOutput("plt_shap_regional", height = "380px")
        )
      ),
      bslib::card(
        bslib::card_header("Explicación Local Real (Waterfall TreeSHAP en Test 2025)"),
        plotly::plotlyOutput("plt_shap_local", height = "320px")
      )
    )
  ),

  # ---- Pestaña 4: Simulador Ex-Ante ----
  bslib::nav_panel(
    title = "Simulador Ex-Ante",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        title = "Perfil del Cultivo y Productor",
        width = 335,
        shiny::div(
          class = "preset-grid",
          shiny::actionButton("pre_costa", "Costa Com.",
                              class = "btn btn-outline-primary"),
          shiny::actionButton("pre_sierra", "Sierra Auto.",
                              class = "btn btn-outline-warning"),
          shiny::actionButton("pre_selva", "Selva Café",
                              class = "btn btn-outline-success")
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::selectInput("sim_region", "Región natural:",
                             choices = c("Costa" = "1", "Sierra" = "2", "Selva" = "3"),
                             selected = "2"),
          shiny::selectInput("sim_ccdd", "Departamento:", choices = choices_ccdd, selected = "21")
        ),
        shiny::selectInput(
          "sim_p204", "Tipo de cultivo (P204_TIPO):",
          choices = stats::setNames(
            c("1", "2", "3"),
            c("Transitorio (papa, maíz, arroz)",
              "Permanente estacional (café, frutales)",
              "Permanente continuo (alfalfa, pastos)")
          ),
          selected = "1"
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::selectInput("sim_p240", "Plaguicidas (P240):",
                             choices = choices_si_no, selected = "1"),
          shiny::selectInput("sim_p238", "Fertilizantes (P238):",
                             choices = choices_si_no, selected = "1")
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::selectInput("sim_p208", "Conducción (P208):",
                             choices = stats::setNames(
                               c("1", "2", "3", "4"),
                               c("Homogéneo", "Asociado", "Disperso", "Vergel")
                             ),
                             selected = "1"),
          shiny::selectInput("sim_p214", "Semilla cert. (P214):",
                             choices = c("No aplica (perm.)" = "0", "Certificada" = "1",
                                         "No certificada" = "2"),
                             selected = "2")
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::selectInput("sim_p212", "Agua (P212):",
                             choices = stats::setNames(
                               c("1", "2", "3"),
                               c("Solo lluvia (secano)", "Río / canal", "Pozo / reservorio")
                             ),
                             selected = "1"),
          shiny::selectInput("sim_p236", "Abono org. (P236):",
                             choices = choices_si_no, selected = "1")
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput("sim_p104", "Sup. total UA (ha):", value = 2.5, min = 0.1,
                              max = 50, step = 0.1),
          shiny::numericInput("sim_parc", "N° parcelas:", value = 2, min = 1, max = 30, step = 1)
        ),
        bslib::accordion(
          open = FALSE,
          bslib::accordion_panel(
            "Servicios y titular (opcional)",
            bslib::layout_columns(
              col_widths = c(6, 6),
              shiny::selectInput("sim_p901", "Crédito 12m (P901):",
                                 choices = choices_si_no, selected = "2"),
              shiny::selectInput("sim_p704", "Asist. téc. (P704):",
                                 choices = choices_si_no, selected = "2")
            ),
            bslib::layout_columns(
              col_widths = c(6, 6),
              shiny::selectInput("sim_p701", "Capacitación (P701):",
                                 choices = choices_si_no, selected = "2"),
              shiny::selectInput("sim_p801", "Asociado (P801):",
                                 choices = choices_si_no, selected = "2")
            ),
            bslib::layout_columns(
              col_widths = c(6, 6),
              shiny::numericInput("sim_edad", "Edad titular:", value = 48, min = 18, max = 90),
              shiny::numericInput("sim_exp", "Experiencia (años):", value = 20, min = 0, max = 70)
            ),
            shiny::selectInput(
              "sim_edu", "Nivel educativo (P1105):",
              choices = c("Sin nivel" = "1", "Primaria" = "3", "Secundaria" = "5",
                          "Superior no univ." = "7", "Superior univ." = "9"),
              selected = "5"
            )
          )
        )
      ),
      shiny::uiOutput("sim_kpi_boxes"),
      shiny::uiOutput("sim_diagnostico"),
      bslib::layout_columns(
        col_widths = c(5, 7),
        bslib::card(
          bslib::card_header("Medidor de Probabilidad Calibrada (Umbral τ* = 30%)"),
          plotly::plotlyOutput("plt_sim_gauge", height = "250px"),
          bslib::card_header("Simulación «¿Qué pasa si...?» (palancas asociativas)"),
          reactable::reactableOutput("tab_sim_palancas")
        ),
        bslib::card(
          bslib::card_header("Explicación TreeSHAP en Vivo (Top 10 factores del perfil)"),
          plotly::plotlyOutput("plt_sim_shap", height = "460px"),
          bslib::card_footer(
            "LightGBM Ex-Ante (lgb_07) + Platt Valid 2024. ",
            "Simulación predictiva/asociativa, no efecto causal."
          )
        )
      )
    )
  ),

  # ---- Pestaña 5: Datos y Acerca ----
  bslib::nav_panel(
    title = "Datos y Acerca",
    bslib::card(
      bslib::card_header("Descargar Tablas Verificadas del Estudio (CSV)"),
      shiny::div(
        class = "d-flex flex-wrap gap-2",
        shiny::downloadButton("dl_test", "Métricas Test 2025 (.csv)", class = "btn-primary"),
        shiny::downloadButton("dl_geo", "Prevalencia Departamental (.csv)",
                              class = "btn-outline-primary"),
        shiny::downloadButton("dl_shap", "TreeSHAP Ex-Ante (.csv)",
                              class = "btn-outline-success"),
        shiny::downloadButton("dl_sub", "Desempeño por Subgrupos (.csv)",
                              class = "btn-outline-secondary"),
        shiny::downloadButton("dl_topk", "Focalización Top-k (.csv)",
                              class = "btn-outline-dark")
      )
    ),
    bslib::card(
      bslib::card_header("Cobertura de Datos y Metodología (ENA 2015–2025)"),
      bslib::navset_card_tab(
        bslib::nav_panel(
          "Acerca del Estudio",
          shiny::div(
            class = "p-3",
            shiny::h5(
              "Predicción ex ante de la orientación al mercado de cultivos agrícolas en el Perú ",
              "mediante modelos de Gradient Boosting e interpretabilidad con TreeSHAP"
            ),
            shiny::p(
              shiny::strong("Autores: "),
              "Anderson Brian Flores Suaña y Harrison Capia Tintaya ",
              "— FINESI, Universidad Nacional del Altiplano."
            ),
            shiny::p(
              shiny::strong("Fuente oficial: "),
              "Encuesta Nacional Agropecuaria (ENA) 2015–2025, INEI (10 campañas, sin 2020; ",
              "1,218,953 cultivos cosechados en 272,494 unidades agropecuarias ≤ 50 ha)."
            ),
            shiny::p(
              shiny::strong("Diseño metodológico: "),
              "Partición temporal estricta sin fuga (Train 2015–2023, Valid 2024, Test 2025), ",
              "diseño muestral complejo (survey por UPM), recalibración logística de Platt ",
              "y explicabilidad exacta TreeSHAP ponderada. Flujo 100 % reproducible en R y Quarto."
            ),
            shiny::hr(),
            shiny::h6("Enlaces de Reproducibilidad y Fuentes Oficiales"),
            shiny::div(
              class = "d-flex flex-wrap gap-2 mt-2",
              shiny::tags$a(
                href = "https://github.com/andersonfloress/ena-peru-orientacion-mercado",
                target = "_blank", rel = "noopener noreferrer",
                class = "btn btn-sm btn-outline-success",
                "Repositorio GitHub (código R + targets + renv)"
              ),
              shiny::tags$a(
                href = "https://andersonfloress.github.io/ena-peru-orientacion-mercado/informe/",
                target = "_blank", rel = "noopener noreferrer",
                class = "btn btn-sm btn-outline-primary",
                "Informe Técnico Reproducible (Quarto HTML)"
              ),
              shiny::tags$a(
                href = "https://proyectos.inei.gob.pe/microdatos/",
                target = "_blank", rel = "noopener noreferrer",
                class = "btn btn-sm btn-outline-secondary",
                "Microdatos Oficiales ENA — INEI"
              )
            )
          )
        ),
        bslib::nav_panel("Población y Filtros F1–F6", reactable::reactableOutput("tab_cascada")),
        bslib::nav_panel("Deflactación IPC (P1001A)", reactable::reactableOutput("tab_ipc"))
      )
    )
  )
)

# --- 4. Lógica del Servidor ---
server <- function(input, output, session) {

  # ---- Pestaña 1: Mapa del Perú con límites fijos y clic interactivo ----
  output$plt_mapa_peru <- plotly::renderPlotly({
    df <- dep_df
    if (input$eda_reg_filtro != "TODAS") {
      df <- df[df$region_modal == input$eda_reg_filtro, , drop = FALSE]
    }
    df$prev_pct <- round(100 * df$prevalencia_pond, 1)
    df$hover <- sprintf(
      paste0(
        "<b>%s</b> (Ranking #%d de 25)<br>Región modal: %s<br>",
        "Mercado: <b>%.1f%%</b> [%.1f%%, %.1f%%]<br>n = %s · UPMs = %s"
      ),
      df$nombre, df$rank_nac, df$region_modal,
      100 * df$prevalencia_pond, 100 * df$ic95_inf, 100 * df$ic95_sup,
      fmt_n(df$n_filas), fmt_n(df$n_upms)
    )
    p <- plotly::plot_ly(
      data = df, type = "choropleth", source = "mapa_peru",
      geojson = geojson_pe, locations = ~codigo, z = ~prev_pct,
      featureidkey = "properties.FIRST_IDDP",
      hovertext = ~hover, hoverinfo = "text",
      colorscale = list(
        c(0, "#FEF3C7"), c(0.30, "#A7F3D0"),
        c(0.65, "#2D6A4F"), c(1, "#1B4332")
      ),
      zmin = 0, zmax = 85,
      marker = list(line = list(color = "#FFFFFF", width = 0.9)),
      colorbar = list(title = "Mercado (%)", x = 0.92, thickness = 14, len = 0.72)
    ) |>
      plotly::layout(
        geo = list(
          projection = list(type = "mercator"),
          lonaxis = list(range = c(-81.8, -68.2)),
          lataxis = list(range = c(-18.6, 0.2)),
          showframe = FALSE, showcoastlines = FALSE, showcountries = FALSE,
          showland = FALSE, bgcolor = "rgba(0,0,0,0)"
        ),
        margin = list(l = 0, r = 0, t = 0, b = 0)
      ) |>
      plotly::event_register("plotly_click")
    cfg_plotly(p)
  })

  # Sincronizar clic en el mapa con el selector de Ficha Departamental
  shiny::observeEvent(plotly::event_data("plotly_click", source = "mapa_peru"), {
    ev <- plotly::event_data("plotly_click", source = "mapa_peru")
    if (!is.null(ev$location) && as.character(ev$location) %in% dep_df$codigo) {
      shiny::updateSelectInput(session, "eda_dep_sel", selected = as.character(ev$location))
    }
  })

  output$eda_ficha_depto <- shiny::renderUI({
    r <- dep_df[dep_df$codigo == input$eda_dep_sel, , drop = FALSE]
    if (nrow(r) == 0L) return(NULL)
    brecha <- 100 * r$prevalencia_pond - 38.45
    signo_b <- sprintf("%+.1f p.p.", brecha)
    shiny::div(
      class = "depto-ficha",
      shiny::strong(sprintf("%s (#%d de 25 en Perú)", r$nombre, r$rank_nac)),
      " · Región modal: ", shiny::strong(r$region_modal), shiny::br(),
      sprintf("Orientación al mercado: %.1f%% (IC 95%%: [%.1f%%, %.1f%%]) · ",
              100 * r$prevalencia_pond, 100 * r$ic95_inf, 100 * r$ic95_sup),
      shiny::strong(paste0(signo_b, " vs. promedio nacional (38.5%)")),
      sprintf(" · n = %s cultivos (%s UPMs)", fmt_n(r$n_filas), fmt_n(r$n_upms))
    )
  })

  # ---- Pestaña 1: Serie temporal (leyenda arriba, cero choque con eje X) ----
  output$plt_serie_temporal <- plotly::renderPlotly({
    df <- d_serie
    df$marco_lbl <- ifelse(df$MARCO == "CONGLOMERADO", "CENAGRO (2015–2022)", "MIDAGRI (2023)")
    if (input$eda_metrica_serie == "prev") {
      df$y_val <- 100 * df$prevalencia_pond
      df$err_up <- 100 * (df$ic95_sup - df$prevalencia_pond)
      df$err_lo <- 100 * (df$prevalencia_pond - df$ic95_inf)
      df$txt <- sprintf(
        "<b>%d</b> (%s)<br>Mercado: <b>%.1f%%</b> [%.1f%%, %.1f%%]<br>UPMs: %s · deff Kish: %.2f",
        df$ANIO, df$marco_lbl, df$y_val, 100 * df$ic95_inf, 100 * df$ic95_sup,
        fmt_n(df$n_upms), df$deff_kish
      )
      cols_marco <- stats::setNames(
        c(pal[["esmeralda"]], pal[["secundario"]]),
        c("CENAGRO (2015–2022)", "MIDAGRI (2023)")
      )
      p <- plotly::plot_ly(
        df, x = ~ANIO, y = ~y_val, color = ~marco_lbl,
        colors = cols_marco,
        type = "scatter", mode = "lines+markers",
        error_y = list(type = "data", symmetric = FALSE, array = ~err_up, arrayminus = ~err_lo),
        hovertext = ~txt, hoverinfo = "text"
      ) |>
        plotly::layout(
          xaxis = list(title = "Año de encuesta", dtick = 1),
          yaxis = list(title = "Mercado (%)", range = c(28, 52)),
          shapes = list(list(
            type = "line", x0 = 2022.5, x1 = 2022.5, y0 = 28, y1 = 52,
            line = list(dash = "dash", color = "#DC2626", width = 1.4)
          )),
          legend = list(orientation = "h", x = 0, y = 1.18, xanchor = "left"),
          margin = list(l = 52, r = 12, t = 34, b = 42)
        )
    } else {
      df$txt <- sprintf(
        "<b>%d</b> (%s)<br>deff Kish: <b>%.2f</b><br>Peso p99: %.1f · Máx: %.1f",
        df$ANIO, df$marco_lbl, df$deff_kish, df$peso_p99, df$peso_max
      )
      cols_marco <- stats::setNames(
        c(pal[["esmeralda"]], pal[["secundario"]]),
        c("CENAGRO (2015–2022)", "MIDAGRI (2023)")
      )
      p <- plotly::plot_ly(
        df, x = ~as.factor(ANIO), y = ~deff_kish, color = ~marco_lbl,
        colors = cols_marco,
        type = "bar", hovertext = ~txt, hoverinfo = "text", textposition = "none"
      ) |>
        plotly::layout(
          xaxis = list(title = "Año de encuesta"),
          yaxis = list(title = "deff Kish (1 + CV²)"),
          legend = list(orientation = "h", x = 0, y = 1.18, xanchor = "left"),
          margin = list(l = 52, r = 12, t = 34, b = 42)
        )
    }
    cfg_plotly(p)
  })

  # ---- Pestaña 1: Top 15 cultivos (hovertext limpio, sin texto en barras) ----
  output$plt_top15_cultivos <- plotly::renderPlotly({
    df <- d_top15[order(d_top15$prevalencia_pond), ]
    df$nom <- factor(df$P204_NOM, levels = df$P204_NOM)
    df$pct <- 100 * df$prevalencia_pond
    df$txt <- sprintf(
      "<b>%s</b><br>Mercado: <b>%.1f%%</b> [%.1f%%, %.1f%%]<br>n = %s (%.1f%% de Train)",
      df$P204_NOM, df$pct, 100 * df$ic95_inf, 100 * df$ic95_sup,
      fmt_n(df$n_filas), df$pct_filas
    )
    p <- plotly::plot_ly(
      df, x = ~pct, y = ~nom, type = "bar", orientation = "h",
      marker = list(color = pal[["esmeralda"]]),
      hovertext = ~txt, hoverinfo = "text", textposition = "none"
    ) |>
      plotly::layout(
        title = list(text = "Top 15 Cultivos en Train (% Orientado al Mercado)",
                     font = list(size = 12, color = "#1B4332")),
        xaxis = list(title = "Orientación al mercado (%)", range = c(0, 105)),
        yaxis = list(title = "", tickfont = list(size = 9.5)),
        margin = list(l = 148, r = 12, t = 30, b = 40)
      )
    cfg_plotly(p)
  })

  # ---- Pestaña 1: Perfil Descriptivo Mercado vs. Autoconsumo ----
  output$plt_perfil_eda <- plotly::renderPlotly({
    vars_g <- c("P240", "P238", "P208", "P212", "P214", "P901", "P704", "P707_1")
    df <- d_perfil[d_perfil$variable %in% vars_g, , drop = FALSE]
    df <- df[match(rev(vars_g), df$variable), ]
    df$etq <- factor(df$etiqueta, levels = df$etiqueta)
    txt_m <- sprintf("<b>%s</b><br>Mercado: <b>%.1f%%</b><br>Brecha: %s",
                     df$etiqueta, df$pct_merc, df$brecha)
    txt_a <- sprintf("<b>%s</b><br>Autoconsumo: <b>%.1f%%</b><br>Brecha: %s",
                     df$etiqueta, df$pct_auto, df$brecha)
    p <- plotly::plot_ly(df, y = ~etq) |>
      plotly::add_trace(
        x = ~pct_merc, name = "Orientado al Mercado", type = "bar", orientation = "h",
        marker = list(color = pal[["esmeralda"]]),
        hovertext = txt_m, hoverinfo = "text", textposition = "none"
      ) |>
      plotly::add_trace(
        x = ~pct_auto, name = "Autoconsumo", type = "bar", orientation = "h",
        marker = list(color = pal[["secundario"]]),
        hovertext = txt_a, hoverinfo = "text", textposition = "none"
      ) |>
      plotly::layout(
        barmode = "group",
        xaxis = list(title = "Adopción ponderada en Train (%)", range = c(0, 90)),
        yaxis = list(title = "", tickfont = list(size = 10.5)),
        legend = list(orientation = "h", x = 0, y = 1.14, xanchor = "left"),
        margin = list(l = 215, r = 15, t = 34, b = 45)
      )
    cfg_plotly(p)
  })

  output$tab_perfil_eda <- reactable::renderReactable({
    df <- d_perfil
    if (input$eda_perfil_bloque != "TODAS") {
      df <- df[df$bloque == input$eda_perfil_bloque, , drop = FALSE]
    }
    out <- data.frame(
      variable = df$etiqueta,
      bloque = df$bloque,
      global = df$global,
      mercado = df$mercado,
      autoconsumo = df$autoconsumo,
      diferencia = df$brecha,
      p_valor = df$p_val,
      stringsAsFactors = FALSE
    )
    mk_react(out, page_size = 16L, searchable = TRUE, columns = list(
      variable = reactable::colDef(name = "Variable (Train 2015–2023)"),
      bloque = reactable::colDef(name = "Bloque", cell = badge_cell, align = "center", width = 110),
      global = reactable::colDef(name = "Global", align = "right", width = 95),
      mercado = reactable::colDef(name = "Mercado", align = "right", width = 95),
      autoconsumo = reactable::colDef(name = "Autoconsumo", align = "right", width = 110),
      diferencia = reactable::colDef(name = "Diferencia", align = "right", width = 105),
      p_valor = reactable::colDef(name = "p-valor survey", align = "right", width = 115)
    ))
  })

  # ---- Pestaña 2: ROC ----
  output$plt_roc <- plotly::renderPlotly({
    df <- d_roc
    if (input$mod_escenario != "ambos") {
      df <- df[df$escenario == input$mod_escenario, , drop = FALSE]
    }
    esc_m <- c(ex_ante = "Ex-Ante", completo = "Completo")
    df$serie <- paste0(unname(esc_m[df$escenario]), " — ", unname(etq_mod[df$modelo]))
    cols_s <- stats::setNames(
      c(pal[["esmeralda"]], pal[["primario"]], pal[["secundario"]],
        "#1B4332", "#1E3A5F", "#9A3412"),
      c("Ex-Ante — LightGBM", "Ex-Ante — XGBoost", "Ex-Ante — ElasticNet",
        "Completo — LightGBM", "Completo — XGBoost", "Completo — ElasticNet")
    )
    p <- plotly::plot_ly()
    for (s in unique(df$serie)) {
      sub <- df[df$serie == s, ]
      is_co <- grepl("^Completo", s)
      p <- p |> plotly::add_trace(
        data = sub, x = ~fpr, y = ~tpr, name = s, type = "scatter", mode = "lines",
        line = list(color = cols_s[[s]], width = 2.2, dash = if (is_co) "dash" else "solid"),
        hovertemplate = paste0("<b>", s, "</b><br>FPR: %{x:.3f}<br>TPR: %{y:.3f}<extra></extra>")
      )
    }
    p <- p |> plotly::layout(
      xaxis = list(title = "1 − Especificidad (FPR)", range = c(0, 1)),
      yaxis = list(title = "Sensibilidad (TPR)", range = c(0, 1)),
      shapes = list(list(type = "line", x0 = 0, y0 = 0, x1 = 1, y1 = 1,
                         line = list(dash = "dot", color = "#9CA3AF"))),
      legend = list(
        orientation = "v", x = 0.50, y = 0.04, xanchor = "left", yanchor = "bottom",
        bgcolor = "rgba(255,255,255,0.88)", bordercolor = "#E2E8F0", borderwidth = 1,
        font = list(size = 9.5)
      ),
      margin = list(l = 52, r = 12, t = 14, b = 45)
    )
    cfg_plotly(p)
  })

  # ---- Pestaña 2: Calibración Platt ----
  output$plt_calibracion <- plotly::renderPlotly({
    df <- d_dec[d_dec$escenario == input$mod_cal_esc, , drop = FALSE]
    df$mod_lbl <- unname(etq_mod[df$modelo])
    df$p_pct <- 100 * df$prob_media_pond
    df$y_pct <- 100 * df$tasa_obs_pond
    df$txt <- sprintf(
      "<b>%s — Decil %d</b><br>Predicho: %.1f%%<br>Observado: %.1f%%<br>n = %s",
      df$mod_lbl, df$decil, df$p_pct, df$y_pct, fmt_n(df$n_filas)
    )
    p <- plotly::plot_ly(
      df, x = ~p_pct, y = ~y_pct, color = ~mod_lbl,
      colors = c("LightGBM" = pal[["esmeralda"]], "XGBoost" = pal[["primario"]],
                 "ElasticNet" = pal[["secundario"]]),
      type = "scatter", mode = "lines+markers", hovertext = ~txt, hoverinfo = "text"
    ) |>
      plotly::layout(
        xaxis = list(title = "Probabilidad predicha media (%)", range = c(0, 100)),
        yaxis = list(title = "Tasa observada de mercado (%)", range = c(0, 100)),
        shapes = list(list(type = "line", x0 = 0, y0 = 0, x1 = 100, y1 = 100,
                           line = list(dash = "dash", color = "#9CA3AF"))),
        legend = list(orientation = "h", x = 0, y = 1.15, xanchor = "left"),
        margin = list(l = 52, r = 10, t = 38, b = 45)
      )
    cfg_plotly(p)
  })

  # ---- Pestaña 2: Sensibilidad 2023 (dodge vertical, cero superposición) ----
  output$plt_sensibilidad <- plotly::renderPlotly({
    df <- rbind(d_test, d_sens)
    df <- df[df$metrica == "roc_auc", , drop = FALSE]
    esc_m <- c(ex_ante = "Ex-Ante", completo = "Completo")
    df$blq <- ifelse(df$bloque == "principal", "Principal (2015–2023)", "Sensibilidad (2023)")
    df$etq <- paste0(unname(esc_m[df$escenario]), " — ", unname(etq_mod[df$modelo]))
    lvls <- rev(c(
      "Ex-Ante — LightGBM", "Ex-Ante — XGBoost", "Ex-Ante — ElasticNet",
      "Completo — LightGBM", "Completo — XGBoost", "Completo — ElasticNet"
    ))
    df$y_num <- match(df$etq, lvls) + ifelse(df$bloque == "principal", 0.16, -0.16)
    df$err_hi <- df$ic95_sup - df$estimado
    df$err_lo <- df$estimado - df$ic95_inf
    df$txt <- sprintf("<b>%s</b><br>%s<br>ROC-AUC: <b>%.4f</b> [%.4f, %.4f]",
                      df$etq, df$blq, df$estimado, df$ic95_inf, df$ic95_sup)
    cols_sens <- stats::setNames(
      c(pal[["primario"]], pal[["secundario"]]),
      c("Principal (2015–2023)", "Sensibilidad (2023)")
    )
    p <- plotly::plot_ly(
      df, x = ~estimado, y = ~y_num, color = ~blq,
      colors = cols_sens,
      type = "scatter", mode = "markers", marker = list(size = 8.5),
      error_x = list(type = "data", symmetric = FALSE, array = ~err_hi, arrayminus = ~err_lo),
      hovertext = ~txt, hoverinfo = "text"
    ) |>
      plotly::layout(
        xaxis = list(title = "ROC-AUC ponderado en Test 2025 (IC 95 % UPM)"),
        yaxis = list(title = "", tickvals = seq_along(lvls), ticktext = lvls,
                     range = c(0.4, 6.6)),
        legend = list(orientation = "h", x = 0, y = 1.14, xanchor = "left"),
        margin = list(l = 152, r = 12, t = 34, b = 45)
      )
    cfg_plotly(p)
  })

  # ---- Pestaña 2: Subgrupos ----
  output$plt_subgrupos <- plotly::renderPlotly({
    df <- d_sub[d_sub$metrica == "roc_auc" & d_sub$dimension != "Global", , drop = FALSE]
    df$etq <- factor(df$subgrupo, levels = rev(df$subgrupo))
    df$err_hi <- df$ic95_sup - df$estimado
    df$err_lo <- df$estimado - df$ic95_inf
    df$txt <- sprintf(
      "<b>%s</b> (%s)<br>ROC-AUC: <b>%.4f</b> [%.4f, %.4f]<br>Prev: %.1f%% · n = %s",
      df$subgrupo, df$dimension, df$estimado, df$ic95_inf, df$ic95_sup,
      100 * df$prev_real_pond, fmt_n(df$n_filas)
    )
    cols_sub <- stats::setNames(
      c(pal[["primario"]], pal[["esmeralda"]]),
      c("Región natural", "Tipo de cultivo")
    )
    p <- plotly::plot_ly(
      df, x = ~estimado, y = ~etq, color = ~dimension,
      colors = cols_sub,
      type = "scatter", mode = "markers", marker = list(size = 9.5),
      error_x = list(type = "data", symmetric = FALSE, array = ~err_hi, arrayminus = ~err_lo),
      hovertext = ~txt, hoverinfo = "text"
    ) |>
      plotly::layout(
        xaxis = list(title = "ROC-AUC ponderado (IC 95 % UPM)", range = c(0.76, 0.90)),
        yaxis = list(title = ""),
        legend = list(orientation = "h", x = 0, y = 1.14, xanchor = "left"),
        margin = list(l = 152, r = 12, t = 34, b = 45)
      )
    cfg_plotly(p)
  })

  # ---- Pestaña 2: Tablas con cabeceras limpias y píldoras ----
  output$tab_metricas <- reactable::renderReactable({
    src <- if (input$mod_bloque == "principal") d_test else d_sens
    escs <- if (input$mod_escenario == "ambos") c("ex_ante", "completo") else input$mod_escenario
    mods <- c("lightgbm", "xgboost", "elasticnet")
    rows <- list()
    for (es in escs) {
      for (mo in mods) {
        s <- src[src$escenario == es & src$modelo == mo, ]
        if (nrow(s) == 0L) next
        ic_s <- function(met) {
          sprintf("%.4f [%.3f, %.3f]", get_m(src, es, mo, met),
                  get_m(src, es, mo, met, "ic95_inf"), get_m(src, es, mo, met, "ic95_sup"))
        }
        rows[[length(rows) + 1L]] <- data.frame(
          Escenario = ifelse(es == "ex_ante", "Ex-Ante (24)", "Completo (28)"),
          Modelo = etq_mod[[mo]],
          ROC = ic_s("roc_auc"),
          PR = ic_s("pr_auc"),
          LL = ic_s("log_loss"),
          Brier = sprintf("%.4f", get_m(src, es, mo, "brier")),
          F1 = sprintf("%.4f (τ=%.2f)", get_m(src, es, mo, "f1"), s$umbral_f1[1L]),
          ECE = fmt_p(get_m(src, es, mo, "ece_10"), 2),
          stringsAsFactors = FALSE
        )
      }
    }
    df_out <- do.call(rbind, rows)
    mk_react(
      df_out, page_size = 6L, searchable = FALSE,
      columns = list(
        Escenario = reactable::colDef(name = "Escenario"),
        Modelo = reactable::colDef(name = "Modelo"),
        ROC = reactable::colDef(name = "ROC-AUC [IC 95%]", minWidth = 150, align = "right"),
        PR = reactable::colDef(name = "PR-AUC [IC 95%]", minWidth = 150, align = "right"),
        LL = reactable::colDef(name = "Log-Loss [IC 95%]", minWidth = 150, align = "right"),
        Brier = reactable::colDef(name = "Brier", align = "right"),
        F1 = reactable::colDef(name = "F1 (τ*)", align = "right"),
        ECE = reactable::colDef(name = "ECE-10", align = "right")
      )
    )
  })

  output$tab_topk <- reactable::renderReactable({
    ks_t <- c(0.10, 0.20, 0.30, 0.40, 0.50)
    get_tk <- function(mod, kv, col) {
      d_topk[[col]][d_topk$modelo == mod & abs(d_topk$k - kv) < 1e-9][1L]
    }
    filas <- lapply(ks_t, function(kv) {
      data.frame(
        top_k = sprintf("%d%%", round(100 * kv)),
        lgb_prec = sprintf("%.1f%% [%.1f%%, %.1f%%]",
                           100 * get_tk("lightgbm", kv, "precision"),
                           100 * get_tk("lightgbm", kv, "precision_ic95_inf"),
                           100 * get_tk("lightgbm", kv, "precision_ic95_sup")),
        lgb_cob = fmt_p(get_tk("lightgbm", kv, "cobertura"), 1),
        lift = sprintf("%.2fx", get_tk("lightgbm", kv, "lift")),
        en_prec = fmt_p(get_tk("elasticnet", kv, "precision"), 1),
        en_cob = fmt_p(get_tk("elasticnet", kv, "cobertura"), 1),
        stringsAsFactors = FALSE
      )
    })
    df <- do.call(rbind, filas)
    mk_react(df, page_size = 6L, searchable = FALSE, columns = list(
      top_k = reactable::colDef(name = "Top-k"),
      lgb_prec = reactable::colDef(name = "LightGBM Precisión [IC 95%]", align = "right"),
      lgb_cob = reactable::colDef(name = "LightGBM Cobertura", align = "right"),
      lift = reactable::colDef(name = "Lift", align = "right"),
      en_prec = reactable::colDef(name = "ElasticNet Precisión", align = "right"),
      en_cob = reactable::colDef(name = "ElasticNet Cobertura", align = "right")
    ))
  })

  output$tab_pareadas <- reactable::renderReactable({
    df <- data.frame(
      mod_a = fmt_modelo_comp(d_cmp$modelo_a),
      mod_b = fmt_modelo_comp(d_cmp$modelo_b),
      metrica = ifelse(d_cmp$metrica %in% names(etq_met), unname(etq_met[d_cmp$metrica]),
                       d_cmp$metrica),
      delta = sprintf("%+.4f", d_cmp$delta_media),
      ic95 = sprintf("[%+.4f, %+.4f]", d_cmp$ic95_inf, d_cmp$ic95_sup),
      sig = ifelse(d_cmp$significativo_95, "Sí (p < 0.05)", "Sin dif. sig."),
      stringsAsFactors = FALSE
    )
    mk_react(df, page_size = 10L, columns = list(
      mod_a = reactable::colDef(name = "Modelo A"),
      mod_b = reactable::colDef(name = "Modelo B"),
      metrica = reactable::colDef(name = "Métrica"),
      delta = reactable::colDef(name = "Δ (A − B)", align = "right"),
      ic95 = reactable::colDef(name = "IC 95 % UPM", align = "right"),
      sig = reactable::colDef(name = "Significativo", cell = badge_cell, align = "center")
    ))
  })

  output$tab_delta_sens <- reactable::renderReactable({
    df <- data.frame(
      esc = ifelse(d_del$escenario == "ex_ante", "Ex-Ante (24)", "Completo (28)"),
      mod = unname(etq_mod[d_del$modelo]),
      met = ifelse(d_del$metrica %in% names(etq_met), unname(etq_met[d_del$metrica]),
                   d_del$metrica),
      princ = sprintf("%.4f", d_del$est_principal),
      sens = sprintf("%.4f", d_del$est_sens2023),
      delta = sprintf("%+.4f", d_del$delta_sens_menos_princ),
      ic95 = sprintf("[%+.4f, %+.4f]", d_del$ic95_inf, d_del$ic95_sup),
      sig = ifelse(d_del$diferencia_sig_95, "Sí (p < 0.05)", "Sin dif. sig."),
      stringsAsFactors = FALSE
    )
    mk_react(df, page_size = 10L, columns = list(
      esc = reactable::colDef(name = "Escenario"),
      mod = reactable::colDef(name = "Modelo"),
      met = reactable::colDef(name = "Métrica"),
      princ = reactable::colDef(name = "Principal", align = "right"),
      sens = reactable::colDef(name = "Sens. 2023", align = "right"),
      delta = reactable::colDef(name = "Δ (Sens − Princ)", align = "right"),
      ic95 = reactable::colDef(name = "IC 95 %", align = "right"),
      sig = reactable::colDef(name = "Significativo", cell = badge_cell, align = "center")
    ))
  })

  # ---- Pestaña 3: TreeSHAP (hovertext limpio + leyenda arriba + códigos traducidos) ----
  output$plt_shap_global <- plotly::renderPlotly({
    df <- if (input$shap_esc == "ex_ante") d_sh_ea else d_sh_co
    if (input$shap_nivel != "TODOS") df <- df[df$nivel == input$shap_nivel, , drop = FALSE]
    df <- utils::head(df[order(-df$shap_abs_pond), ], input$shap_topk)
    df <- df[order(df$shap_abs_pond), ]
    df$etq <- factor(df$etiqueta, levels = df$etiqueta)
    df$txt <- sprintf("<b>%s</b> (%s)<br>Media |SHAP|: <b>%.4f</b><br>Participación: %.1f%%",
                      df$etiqueta, df$nivel, df$shap_abs_pond, df$pct_importancia_pond)
    p <- plotly::plot_ly(
      df, x = ~shap_abs_pond, y = ~etq, color = ~nivel,
      colors = c("Cultivo" = pal[["esmeralda"]], "UA" = pal[["primario"]],
                 "Titular" = pal[["secundario"]]),
      type = "bar", orientation = "h",
      hovertext = ~txt, hoverinfo = "text", textposition = "none"
    ) |>
      plotly::layout(
        xaxis = list(title = "Media ponderada de |SHAP| (log-odds)"),
        yaxis = list(title = "", tickfont = list(size = 10)),
        legend = list(orientation = "h", x = 0, y = 1.12, xanchor = "left"),
        margin = list(l = 180, r = 15, t = 34, b = 45)
      )
    cfg_plotly(p)
  })

  output$plt_shap_regional <- plotly::renderPlotly({
    top8 <- utils::head(d_sh_ea[order(-d_sh_ea$shap_abs_pond), ], 8L)
    df <- d_sh_rg[d_sh_rg$variable %in% top8$variable, , drop = FALSE]
    df$etq <- factor(df$etiqueta, levels = rev(top8$etiqueta))
    df$txt <- sprintf(
      "<b>%s — %s</b><br>Participación regional: <b>%.1f%%</b><br>Media |SHAP|: %.3f",
      df$region_nombre, df$etiqueta, df$pct_importancia_pond, df$shap_abs_pond
    )
    p <- plotly::plot_ly(
      df, x = ~pct_importancia_pond, y = ~etq, color = ~region_nombre,
      symbol = ~region_nombre, symbols = c("circle", "triangle-up", "square"),
      colors = c("Costa" = pal[["primario"]], "Sierra" = pal[["secundario"]],
                 "Selva" = pal[["esmeralda"]]),
      type = "scatter", mode = "markers", marker = list(size = 10),
      hovertext = ~txt, hoverinfo = "text"
    ) |>
      plotly::layout(
        xaxis = list(title = "Participación en TreeSHAP regional (%)", range = c(0, 22)),
        yaxis = list(title = "", tickfont = list(size = 10)),
        legend = list(orientation = "h", x = 0, y = 1.12, xanchor = "left"),
        margin = list(l = 180, r = 15, t = 34, b = 45)
      )
    cfg_plotly(p)
  })

  output$plt_shap_local <- plotly::renderPlotly({
    df <- d_sh_loc[d_sh_loc$caso == input$shap_caso_local, , drop = FALSE]
    df <- utils::head(df[order(-abs(df$shap_logodds)), ], 10L)
    df <- df[order(df$shap_logodds), ]
    val_hum <- mapply(traducir_valor_inei, df$variable, df$valor_obs, USE.NAMES = FALSE)
    df$lbl <- factor(paste0(df$etiqueta, ": ", val_hum),
                     levels = paste0(df$etiqueta, ": ", val_hum))
    df$dir <- ifelse(df$shap_logodds >= 0, "Empuja a Mercado (+)", "Empuja a Autoconsumo (−)")
    df$txt <- sprintf("<b>%s</b><br>Contribución: <b>%+.4f log-odds</b>",
                      as.character(df$lbl), df$shap_logodds)
    cols_loc <- stats::setNames(
      c(pal[["esmeralda"]], pal[["secundario"]]),
      c("Empuja a Mercado (+)", "Empuja a Autoconsumo (−)")
    )
    p <- plotly::plot_ly(
      df, x = ~shap_logodds, y = ~lbl, color = ~dir,
      colors = cols_loc,
      type = "bar", orientation = "h",
      hovertext = ~txt, hoverinfo = "text", textposition = "none"
    ) |>
      plotly::layout(
        xaxis = list(title = "Contribución exacta TreeSHAP (log-odds)"),
        yaxis = list(title = "", tickfont = list(size = 10)),
        legend = list(orientation = "h", x = 0, y = 1.14, xanchor = "left"),
        margin = list(l = 245, r = 15, t = 34, b = 45)
      )
    cfg_plotly(p)
  })

  # ---- Pestaña 4: Simulador Ex-Ante en Vivo ----
  shiny::observeEvent(input$pre_costa, {
    shiny::updateSelectInput(session, "sim_region", selected = "1")
    shiny::updateSelectInput(session, "sim_ccdd", selected = "14")
    shiny::updateSelectInput(session, "sim_p204", selected = "1")
    shiny::updateSelectInput(session, "sim_p240", selected = "1")
    shiny::updateSelectInput(session, "sim_p238", selected = "1")
    shiny::updateSelectInput(session, "sim_p208", selected = "1")
    shiny::updateSelectInput(session, "sim_p214", selected = "1")
    shiny::updateSelectInput(session, "sim_p212", selected = "2")
    shiny::updateNumericInput(session, "sim_p104", value = 5.0)
  })

  shiny::observeEvent(input$pre_sierra, {
    shiny::updateSelectInput(session, "sim_region", selected = "2")
    shiny::updateSelectInput(session, "sim_ccdd", selected = "21")
    shiny::updateSelectInput(session, "sim_p204", selected = "3")
    shiny::updateSelectInput(session, "sim_p240", selected = "2")
    shiny::updateSelectInput(session, "sim_p238", selected = "2")
    shiny::updateSelectInput(session, "sim_p208", selected = "2")
    shiny::updateSelectInput(session, "sim_p214", selected = "0")
    shiny::updateSelectInput(session, "sim_p212", selected = "1")
    shiny::updateNumericInput(session, "sim_p104", value = 1.2)
  })

  shiny::observeEvent(input$pre_selva, {
    shiny::updateSelectInput(session, "sim_region", selected = "3")
    shiny::updateSelectInput(session, "sim_ccdd", selected = "22")
    shiny::updateSelectInput(session, "sim_p204", selected = "2")
    shiny::updateSelectInput(session, "sim_p240", selected = "1")
    shiny::updateSelectInput(session, "sim_p238", selected = "1")
    shiny::updateSelectInput(session, "sim_p208", selected = "1")
    shiny::updateSelectInput(session, "sim_p214", selected = "0")
    shiny::updateSelectInput(session, "sim_p212", selected = "1")
    shiny::updateNumericInput(session, "sim_p104", value = 6.0)
  })

  sim_fila <- shiny::reactive({
    p213_val <- if (input$sim_p212 == "1") "0" else "1"
    data.frame(
      P104_SUP_ha = as.numeric(input$sim_p104),
      NUM_PARCELAS = as.integer(input$sim_parc),
      P111_1 = "1",
      P204_TIPO = input$sim_p204,
      P208 = input$sim_p208,
      P212 = input$sim_p212,
      P213 = p213_val,
      P214 = input$sim_p214,
      P236 = input$sim_p236,
      P238 = input$sim_p238,
      P240 = input$sim_p240,
      P301A_3 = "2",
      P701 = input$sim_p701,
      P704 = input$sim_p704,
      P801 = input$sim_p801,
      P901 = input$sim_p901,
      P905 = "2",
      P1103 = "1",
      P1104_A = as.numeric(input$sim_edad),
      P1105 = input$sim_edu,
      P1106 = "1",
      P101 = as.numeric(input$sim_exp),
      REGION = input$sim_region,
      CCDD = input$sim_ccdd,
      stringsAsFactors = FALSE
    )
  })

  sim_res <- shiny::reactive({
    predecir_simulador(sim_fila())
  })

  output$sim_kpi_boxes <- shiny::renderUI({
    r <- sim_res()
    es_merc <- r$p_cal >= r$umbral
    col_estado <- if (es_merc) "#2D6A4F" else "#D55E00"
    col_clas <- if (es_merc) "#1B4332" else "#B45309"
    bslib::layout_columns(
      col_widths = c(4, 4, 4),
      bslib::value_box(
        title = "Probabilidad Calibrada (Mercado)",
        value = fmt_p(r$p_cal, 1),
        paste0("Cruda: ", fmt_p(r$p_raw, 1), " → Platt Valid 2024"),
        theme = bslib::value_box_theme(bg = col_estado, fg = "#FFFFFF")
      ),
      bslib::value_box(
        title = "Clasificación (τ* = 30%)",
        value = if (es_merc) "Orientado al Mercado" else "Riesgo Autoconsumo",
        "Umbral óptimo F1 ponderado",
        theme = bslib::value_box_theme(bg = col_clas, fg = "#FFFFFF")
      ),
      bslib::value_box(
        title = "Principal Impulsor TreeSHAP",
        value = shiny::span(style = "font-size: 1.15rem;", r$shap_df$etiqueta[1L]),
        sprintf("Contribución: %+.3f log-odds", r$shap_df$shap[1L]),
        theme = bslib::value_box_theme(bg = "#0072B2", fg = "#FFFFFF")
      )
    )
  })

  output$sim_diagnostico <- shiny::renderUI({
    r <- sim_res()
    es_merc <- r$p_cal >= r$umbral
    dep_nom <- map_ccdd_nom[[input$sim_ccdd]]
    reg_nom <- c("1" = "Costa", "2" = "Sierra", "3" = "Selva")[[input$sim_region]]
    pos_df <- r$shap_df[r$shap_df$shap > 0, , drop = FALSE]
    neg_df <- r$shap_df[r$shap_df$shap < 0, , drop = FALSE]
    top_pos <- if (nrow(pos_df) > 0L) pos_df$etiqueta[1L] else "ninguno"
    top_neg <- if (nrow(neg_df) > 0L) neg_df$etiqueta[1L] else "ninguno"
    shiny::div(
      class = if (es_merc) "sim-diag mb-2" else "sim-diag warn mb-2",
      shiny::strong("Diagnóstico automático: "),
      sprintf(
        paste0(
          "Para este perfil en %s (%s), el modelo estima una probabilidad calibrada de ",
          "%.1f%% (%s). El mayor impulso hacia el mercado proviene de «%s», ",
          "mientras que el mayor freno hacia autoconsumo es «%s»."
        ),
        dep_nom, reg_nom, 100 * r$p_cal,
        if (es_merc) "por encima del umbral 30 %" else "bajo el umbral 30 %",
        top_pos, top_neg
      )
    )
  })

  output$plt_sim_gauge <- plotly::renderPlotly({
    r <- sim_res()
    es_merc <- r$p_cal >= r$umbral
    p <- plotly::plot_ly(
      type = "indicator", mode = "gauge+number",
      value = round(100 * r$p_cal, 1),
      number = list(suffix = "%", font = list(size = 30, color = "#0F172A")),
      gauge = list(
        axis = list(range = list(0, 100), ticksuffix = "%"),
        bar = list(color = if (es_merc) pal[["esmeralda"]] else pal[["secundario"]]),
        bgcolor = "#F1F5F9",
        steps = list(
          list(range = c(0, 30), color = "#FFEDD5"),
          list(range = c(30, 100), color = "#DCFCE7")
        ),
        threshold = list(
          line = list(color = "#1B4332", width = 3),
          thickness = 0.8, value = 30
        )
      )
    ) |>
      plotly::layout(margin = list(l = 42, r = 42, t = 22, b = 12))
    cfg_plotly(p)
  })

  output$tab_sim_palancas <- reactable::renderReactable({
    base_f <- sim_fila()
    base_p <- sim_res()$p_cal
    eval_cambio <- function(etq, col, val_nuevo, col2 = NULL, val2 = NULL) {
      if (as.character(base_f[[col]]) == as.character(val_nuevo)) {
        return(data.frame(Palanca = etq, Prob = fmt_p(base_p, 1),
                          Cambio = "Ya activo", stringsAsFactors = FALSE))
      }
      f2 <- base_f
      f2[[col]] <- val_nuevo
      if (!is.null(col2)) f2[[col2]] <- val2
      p2 <- predecir_simulador(f2)$p_cal
      data.frame(
        Palanca = etq,
        Prob = fmt_p(p2, 1),
        Cambio = sprintf("%+.1f p.p.", 100 * (p2 - base_p)),
        stringsAsFactors = FALSE
      )
    }
    rows <- list(
      eval_cambio("Adoptar plaguicidas (P240 = Sí)", "P240", "1"),
      eval_cambio("Adoptar fertilizantes (P238 = Sí)", "P238", "1"),
      eval_cambio("Conducción homogénea (P208 = 1)", "P208", "1"),
      eval_cambio("Acceso a riego (P212 = Río/canal)", "P212", "2", "P213", "1")
    )
    if (base_f$P204_TIPO == "1") {
      rows[[length(rows) + 1L]] <- eval_cambio("Semilla certificada (P214 = Sí)", "P214", "1")
    }
    df <- do.call(rbind, rows)
    mk_react(df, page_size = 5L, searchable = FALSE, columns = list(
      Palanca = reactable::colDef(name = "Escenario hipotético"),
      Prob = reactable::colDef(name = "Nueva prob.", align = "right", width = 92),
      Cambio = reactable::colDef(name = "Δ (p.p.)", align = "right", width = 92)
    ))
  })

  output$plt_sim_shap <- plotly::renderPlotly({
    r <- sim_res()
    top10 <- utils::head(r$shap_df, 10L)
    top10 <- top10[order(top10$shap), ]
    top10$etq <- factor(top10$etiqueta, levels = top10$etiqueta)
    top10$dir <- ifelse(top10$shap >= 0, "Aumenta prob. Mercado (+)",
                        "Empuja a Autoconsumo (−)")
    top10$txt <- sprintf("<b>%s</b><br>SHAP: <b>%+.4f log-odds</b>",
                         top10$etiqueta, top10$shap)
    cols_sim <- stats::setNames(
      c(pal[["esmeralda"]], pal[["secundario"]]),
      c("Aumenta prob. Mercado (+)", "Empuja a Autoconsumo (−)")
    )
    p <- plotly::plot_ly(
      top10, x = ~shap, y = ~etq, color = ~dir,
      colors = cols_sim,
      type = "bar", orientation = "h",
      hovertext = ~txt, hoverinfo = "text", textposition = "none"
    ) |>
      plotly::layout(
        xaxis = list(title = "Contribución exacta TreeSHAP (log-odds)"),
        yaxis = list(title = "", tickfont = list(size = 10.5)),
        legend = list(orientation = "h", x = 0, y = 1.10, xanchor = "left"),
        margin = list(l = 195, r = 15, t = 34, b = 45)
      )
    cfg_plotly(p)
  })

  # ---- Pestaña 5: Reproducibilidad y Descargas ----
  output$tab_cascada <- reactable::renderReactable({
    df <- data.frame(
      camp = d_casc$ANIO,
      f14 = fmt_n(d_casc$filas_f1_f4),
      f6 = fmt_n(d_casc$filas_f6),
      uas = fmt_n(d_casc$uas_f6),
      excl = fmt_n(d_casc$filas_excluidas_f6),
      ret = sprintf("%.2f%%", d_casc$pct_filas_retenidas),
      stringsAsFactors = FALSE
    )
    mk_react(
      df, page_size = 12L, searchable = FALSE,
      columns = list(
        camp = reactable::colDef(name = "Campaña"),
        f14 = reactable::colDef(name = "Filas (F1–F4)", align = "right"),
        f6 = reactable::colDef(name = "Filas Final (F6)", align = "right"),
        uas = reactable::colDef(name = "UAs Final (F6)", align = "right"),
        excl = reactable::colDef(name = "Excluidas F6", align = "right"),
        ret = reactable::colDef(name = "% Retenido", align = "right")
      ),
      row_style = function(index) {
        if (df$camp[index] == "TOTAL") {
          list(fontWeight = "700", background = "#EDF6F0",
               borderTop = "2px solid #1B4332")
        }
      }
    )
  })

  output$tab_ipc <- reactable::renderReactable({
    df <- data.frame(
      camp = d_ipc$ANIO,
      defl = sprintf("%.4f", d_ipc$deflactor_base_dic2021),
      nom = fmt_n(d_ipc$mediana_nominal),
      real = fmt_n(d_ipc$mediana_real_dic2021),
      stringsAsFactors = FALSE
    )
    mk_react(df, page_size = 12L, searchable = FALSE, columns = list(
      camp = reactable::colDef(name = "Campaña"),
      defl = reactable::colDef(name = "Deflactor (dic. 21 = 1)", align = "right"),
      nom = reactable::colDef(name = "Mediana Nominal (S/)", align = "right"),
      real = reactable::colDef(name = "Mediana Real dic. 21 (S/)", align = "right")
    ))
  })

  output$dl_test <- shiny::downloadHandler(
    filename = function() "ena_metricas_test2025.csv",
    content = function(file) utils::write.csv(d_test, file, row.names = FALSE)
  )
  output$dl_geo <- shiny::downloadHandler(
    filename = function() "ena_prevalencia_departamentos.csv",
    content = function(file) utils::write.csv(d_geo, file, row.names = FALSE)
  )
  output$dl_shap <- shiny::downloadHandler(
    filename = function() "ena_treeshap_ex_ante.csv",
    content = function(file) utils::write.csv(d_sh_ea, file, row.names = FALSE)
  )
  output$dl_sub <- shiny::downloadHandler(
    filename = function() "ena_subgrupos_test2025.csv",
    content = function(file) utils::write.csv(d_sub, file, row.names = FALSE)
  )
  output$dl_topk <- shiny::downloadHandler(
    filename = function() "ena_focalizacion_topk_test2025.csv",
    content = function(file) utils::write.csv(d_topk, file, row.names = FALSE)
  )
}

shiny::shinyApp(ui = ui, server = server)
