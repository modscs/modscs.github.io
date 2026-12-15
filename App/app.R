
# ============================================================
# ModSCS² - CENAMAD / UdeC
# Modelo predictivo de secuestro de carbono y sustentabilidad productiva de suelos forestales
# Pinus radiata - Chile
# Version interna 2.0 - multilingue
#
# Actualizaciones:
# - Logos institucionales
# - Visor cartografico interactivo
# - Seleccion de suelo mediante mapa
# - Interfaz web optimizada
# - Compatibilidad prevista con Shinylive
# ============================================================


# ============================================================
# 0. INSTALACION AUTOMATICA DE PAQUETES
# ============================================================

es_webr <- grepl(
  "wasm|emscripten",
  R.version$platform,
  ignore.case = TRUE
)

paquetes <- c(
  "shiny",
  "bslib",
  "plotly",
  "ggplot2",
  "DT",
  "bsicons",
  "leaflet",
  "jsonlite",
  "htmlwidgets"
)

if (!es_webr) {
  
  paquetes_faltantes <- paquetes[
    !paquetes %in% rownames(installed.packages())
  ]
  
  if (length(paquetes_faltantes) > 0) {
    
    install.packages(
      paquetes_faltantes,
      repos = "https://cloud.r-project.org",
      dependencies = NA
    )
    
  }
}


# ============================================================
# 1. CARGAR LIBRERIAS
# ============================================================

library(shiny)
library(bslib)
library(plotly)
library(ggplot2)
library(DT)
library(bsicons)
library(leaflet)
library(htmlwidgets)

# ============================================================
# 2. CONFIGURACION GENERAL
# ============================================================

color_azul   <- "#234B70"
color_verde  <- "#31805B"
color_suelo  <- "#A47748"
color_piso   <- "#B6A05C"
color_total  <- "#275C85"
color_fondo  <- "#F4F6F9"

# Colores cartograficos

colores_suelos <- c(
  "Arenas"       = "#D9D9D9",
  "Trumaos"      = "#42A56A",
  "Graniticos"   = "#D97706",
  "Metamorficos" = "#956CC1"
)

# Nombres visibles en la interfaz

tipos_suelo <- c(
  "Arenas" = "Arenas",
  "Trumaos" = "Trumaos",
  "Graníticos" = "Graniticos",
  "Metamórficos" = "Metamorficos"
)

etiquetas_suelos <- c(
  "Arenas"       = "Arenas",
  "Trumaos"      = "Trumaos",
  "Graniticos"   = "Graníticos",
  "Metamorficos" = "Metamórficos"
)


# ============================================================
# 3. IDENTIFICACION AUTOMATICA DE LOGOS
# ============================================================

buscar_logo <- function(patron) {
  
  archivos <- list.files(
    "www",
    pattern = "\\.(png|jpg|jpeg|svg|webp)$",
    ignore.case = TRUE
  )
  
  encontrados <- archivos[
    grepl(
      patron,
      archivos,
      ignore.case = TRUE
    )
  ]
  
  if (length(encontrados) == 0) {
    return(NULL)
  }
  
  prioridad <- match(tolower(tools::file_ext(encontrados)),
                     c("jpg", "jpeg", "png", "svg", "webp"))
  encontrados[order(prioridad)][1]
}

logo_udec <- buscar_logo("^Logo_UdeC\\.")

logo_cenamad <- buscar_logo("^Logo_CENAMAD\\.")

crear_logo <- function(
    archivo,
    descripcion,
    clase = "") {
  
  if (is.null(archivo)) {
    return(NULL)
  }
  
  tags$img(
    src = archivo,
    alt = descripcion,
    title = descripcion,
    class = paste(
      "institution-logo",
      clase
    )
  )
}


# ============================================================
# 4. CARGAR Y PREPARAR GEOJSON
# ============================================================

# Cartografia en coordenadas WGS84 (EPSG:4326)
# Campo de clasificacion: Mat_parent

archivo_mapa <- file.path(
  "data",
  "Suelos_proyecto_cenamad_GCS.json"
)

campo_suelo <- "Mat_parent"


# ------------------------------------------------------------
# 4.1 Homologacion de categorias de suelo
# ------------------------------------------------------------

equivalencias_suelos <- c(
  
  "Arenas" = "Arenas",
  
  "Cenizas volcanicas recientes (Trumaos)" = "Trumaos",
  "Cenizas volcánicas recientes (Trumaos)" = "Trumaos",
  "Trumaos" = "Trumaos",
  
  "Granitico" = "Graniticos",
  "Granítico" = "Graniticos",
  "Graniticos" = "Graniticos",
  "Graníticos" = "Graniticos",
  
  "Metamorfico" = "Metamorficos",
  "Metamórfico" = "Metamorficos",
  "Metamorficos" = "Metamorficos",
  "Metamórficos" = "Metamorficos"
)


# ------------------------------------------------------------
# 4.2 Leer y preparar el GeoJSON
# ------------------------------------------------------------

preparar_mapa <- function(archivo) {
  
  if (!file.exists(archivo)) {
    
    stop(
      paste(
        "No se encontro el archivo:",
        archivo
      )
    )
  }
  
  # Leer archivo GeoJSON
  
  geo <- jsonlite::fromJSON(
    archivo,
    simplifyVector = FALSE
  )
  
  # Verificar formato
  
  if (!identical(geo$type, "FeatureCollection")) {
    
    stop(
      "El archivo no corresponde a un GeoJSON FeatureCollection."
    )
  }
  
  features <- geo$features
  
  if (length(features) == 0) {
    
    stop("El GeoJSON no contiene poligonos.")
  }
  
  # Verificar campo de clasificacion
  
  if (!campo_suelo %in% names(features[[1]]$properties)) {
    
    stop(
      paste(
        "No se encontro el campo:",
        campo_suelo
      )
    )
  }
  
  
  # Extraer los valores del campo Mat_parent
  
  valores_originales <- vapply(
    
    features,
    
    function(f) {
      
      valor <- f$properties[[campo_suelo]]
      
      if (is.null(valor) || length(valor) != 1) {
        
        return(NA_character_)
        
      }
      
      trimws(as.character(valor))
    },
    
    character(1)
  )
  
  
  # Homologar categorias
  
  categorias <- unname(
    equivalencias_suelos[valores_originales]
  )
  
  
  # ----------------------------------------------------------
  # Diagnostico en la consola
  # ----------------------------------------------------------
  
  cat("\n")
  cat("========================================\n")
  cat("DIAGNOSTICO CARTOGRAFICO - MODSCS\n")
  cat("========================================\n")
  
  cat(
    "Archivo:",
    basename(archivo),
    "\n"
  )
  
  cat(
    "Campo utilizado:",
    campo_suelo,
    "\n"
  )
  
  cat(
    "Poligonos originales:",
    length(features),
    "\n"
  )
  
  cat("\nCategorias originales:\n")
  
  print(
    table(
      valores_originales,
      useNA = "ifany"
    )
  )
  
  cat("\nCategorias homologadas:\n")
  
  print(
    table(
      categorias,
      useNA = "ifany"
    )
  )
  
  
  # Identificar categorias no reconocidas
  
  if (any(is.na(categorias))) {
    
    cat("\nCategorias no reconocidas:\n")
    
    print(
      unique(
        valores_originales[is.na(categorias)]
      )
    )
  }
  
  
  # Conservar solamente los cuatro grupos de suelo
  
  conservar <- which(
    !is.na(categorias)
  )
  
  features <- features[conservar]
  
  categorias <- categorias[conservar]
  
  if (length(features) == 0) {
    
    stop(
      "No se encontraron categorias de suelo compatibles."
    )
  }
  
  
  # ----------------------------------------------------------
  # Agregar propiedades necesarias para Leaflet
  # ----------------------------------------------------------
  
  for (i in seq_along(features)) {
    
    categoria <- categorias[i]
    
    features[[i]]$properties <- list(
      
      id_modscs = paste0(
        "suelo_",
        i
      ),
      
      tipo_suelo = categoria,
      
      nombre_suelo = unname(
        etiquetas_suelos[categoria]
      ),
      
      color_suelo = unname(
        colores_suelos[categoria]
      )
    )
  }
  
  
  # Crear GeoJSON final
  
  geo_final <- list(
    
    type = "FeatureCollection",
    
    features = features
  )
  
  
  cat(
    "\nPoligonos incorporados:",
    length(features),
    "\n"
  )
  
  cat("========================================\n")
  cat("\n")
  
  
  # Resultado final
  
  list(
    
    geojson = geo_final,
    
    campo = campo_suelo,
    
    cantidad = length(features),
    
    categorias = table(categorias)
  )
}


# ------------------------------------------------------------
# 4.3 Preparar cartografia
# ------------------------------------------------------------

mapa_preparado <- tryCatch(
  
  preparar_mapa(
    archivo_mapa
  ),
  
  error = function(e) {
    
    message(
      "Advertencia cartografica: ",
      conditionMessage(e)
    )
    
    list(
      error = conditionMessage(e)
    )
  }
)


# ============================================================
# 5. BASE DE DATOS DE MODELOS PREDICTIVOS
# ============================================================

modelos <- data.frame(
  
  Suelo = c(
    "Arenas",
    "Trumaos",
    "Graniticos",
    "Metamorficos"
  ),
  
  V_min = c(
    333.8,
    387.6,
    362.9,
    252.7
  ),
  
  V_max = c(
    625.4,
    646.3,
    669.8,
    690.4
  ),
  
  # Carbono total
  
  CT_a = c(
    30.39 + 136.66 * 0,  # Arenas (S = 0), Bozo et al., tabla 4
    30.39 + 136.66 * 1,  # Trumaos (S = 1), Bozo et al., tabla 4
    47.461,
    -190.139
  ),
  
  CT_b = c(
    0.61,
    0.61,
    0.737,
    1.64
  ),
  
  CT_R2 = c(
    0.910,
    0.910,
    0.586,
    0.768
  ),
  
  # Carbono organico del suelo
  
  CS_a = c(
    3.61 + 148.95 * 0,  # Arenas (S = 0), Bozo et al., tabla 3
    3.61 + 148.95 * 1,  # Trumaos (S = 1), Bozo et al., tabla 3
    38.083,
    -206.553
  ),
  
  CS_b = c(
    0.26,
    0.26,
    0.376,
    1.305
  ),
  
  CS_R2 = c(
    0.880,
    0.880,
    0.267,
    0.679
  ),
  
  # Carbono en biomasa total
  # Arenas y trumaos: ajustes adicionales facilitados por Daniel Bozo
  # con datos de Bozo et al. (2024); modelos preliminares no publicados.
  
  CB_a = c(
    9.9292,
    8.9486,
    11.39,
    12.954
  ),
  
  CB_b = c(
    0.3416,
    0.3353,
    0.322,
    0.316
  ),
  
  CB_R2 = c(
    0.988,
    0.991,
    0.999,
    0.999
  ),
  
  # Carbono del piso forestal
  # Arenas y trumaos: ajustes adicionales de Daniel Bozo (R2 = 0.32).
  
  CP_a = c(
    6.8846,
    0.8929,
    -2.011,
    3.46
  ),
  
  CP_b = c(
    0.024673,
    0.024673,
    0.039,
    0.019
  ),
  
  CP_R2 = c(
    0.32,
    0.32,
    0.482,
    0.244
  ),
  
  Referencia = c(
    "Bozo et al. (2024)",
    "Bozo et al. (2024)",
    "Asmussen et al. (2025)",
    "Asmussen et al. (2025)"
  ),
  
  stringsAsFactors = FALSE
)


# ============================================================
# 6. FUNCIONES DEL MOTOR DE CALCULO
# ============================================================

calcular_carbono <- function(a, b, volumen) {
  
  if (is.na(a) || is.na(b)) {
    return(NA_real_)
  }
  
  a + b * volumen
}


formato_numero <- function(
    x,
    decimales = 2, idioma = "es") {
  
  if (
    length(x) == 0 ||
    is.na(x)
  ) {
    return("NA")
  }
  
  formatC(
    x,
    format = "f",
    digits = decimales,
    big.mark = if (idioma == "en") "," else ".",
    decimal.mark = if (idioma == "en") "." else ","
  )
}


formato_ecuacion <- function(a, b, idioma = "es") {
  
  if (is.na(a) || is.na(b)) {
    return(traducir("Modelo no disponible", idioma))
  }
  
  paste0(
    "C = ",
    format(
      a,
      trim = TRUE,
      decimal.mark = if (idioma == "en") "." else ","
    ),
    
    ifelse(
      b >= 0,
      " + ",
      " - "
    ),
    
    format(
      abs(b),
      trim = TRUE,
      decimal.mark = if (idioma == "en") "." else ","
    ),
    
    " × V"
  )
}


# ============================================================
# 7. TARJETAS DE RESULTADOS
# ============================================================

tarjeta_carbono <- function(
    titulo,
    valor,
    color,
    icono,
    r2 = NA,
    total = FALSE,
    porcentaje = NA_real_, idioma = "es") {
  
  disponible <- !is.na(valor)
  
  div(
    
    class = if (total) {
      "carbon-card total-card"
    } else {
      "carbon-card"
    },
    
    style = paste0(
      
      "border-left: 5px solid ",
      
      ifelse(
        disponible,
        color,
        "#B8BEC5"
      ),
      
      ";"
    ),
    
    div(
      
      class = "carbon-header",
      
      div(
        
        class = "carbon-icon",
        
        style = paste0(
          "color:", color, ";",
          "background-color:", color, "15;"
        ),
        
        bs_icon(
          icono,
          size = "1.4rem"
        )
      ),
      
      div(
        class = "carbon-title",
        titulo
      )
    ),
    
    div(
      
      class = "carbon-value",
      
      style = paste0(
        
        "color:",
        
        ifelse(
          disponible,
          color,
          "#A0A7AE"
        ),
        
        ";"
      ),
      
      formato_numero(valor, idioma = idioma),
      if (is.finite(porcentaje)) span(class = "carbon-percent",
                                      paste0(" (", formato_numero(porcentaje, 1, idioma), " %)"))
    ),
    
    div(
      
      class = "carbon-unit",
      
      if (disponible) {
        "Mg C/ha"
      } else {
        traducir("Modelo no disponible", idioma)
      }
    ),
    
    div(
      
      class = "carbon-r2",
      
      if (!is.na(r2)) {
        
        paste0(
          "R² = ",
          formato_numero(
            r2,
            3, idioma
          )
        )
        
      } else {
        
        traducir("Sin ecuación predictiva publicada", idioma)
      }
    )
  )
}


# ============================================================
# 8. TEMA GRAFICO
# ============================================================

tema_modscs <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = color_azul,
  secondary = color_verde,
  bg = color_fondo,
  fg = "#263746",
  base_font = "Arial"
)


# ============================================================
# 9. ESTILOS CSS
# ============================================================

estilos_css <- "

body {
    background: #F4F6F9;
    font-family: Arial, sans-serif;
    color: #263746;
    margin: 0;
}

/* ENCABEZADO INSTITUCIONAL */

.institution-header {
    background: white;
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 30px;
    padding: 20px 32px;
    border-bottom: 1px solid #E1E6EB;
}

.institution-title {
    display: flex;
    flex-direction: column;
    justify-content: center;
    min-width: 250px;
}

.institution-name {
    color: #234B70;
    font-size: 34px;
    font-weight: 800;
    letter-spacing: 1px;
    line-height: 1.1;
}

.institution-subtitle {
    color: #647587;
    font-size: 13px;
    margin-top: 6px;
}

.institution-logos {
    display: flex;
    align-items: center;
    justify-content: flex-end;
    gap: 24px;
    flex-wrap: wrap;
}

.institution-logo {
    display: block;
    max-height: 58px;
    max-width: 190px;
    width: auto;
    height: auto;
    object-fit: contain;
}

.logo-udec {
    max-height: 65px;
    max-width: 140px;
}

.logo-forestales {
    max-width: 200px;
}

.logo-cenamad {
    max-width: 200px;
}

.logo-anid {
    max-height: 65px;
    max-width: 90px;
}

/* MENU DE NAVEGACION */

.navbar {
    background: #234B70 !important;
    border-bottom: 3px solid #31805B;
    min-height: 52px;
    padding: 3px 25px;
}

.navbar-brand {
    color: white !important;
    font-weight: 700;
}

.navbar .nav-link {
    color: #DDE8F1 !important;
    font-size: 14px;
    font-weight: 500;
    padding: 13px 20px !important;
}

.navbar .nav-link.active {
    color: white !important;
    font-weight: 700;
    background: rgba(255,255,255,0.10);
    border-radius: 5px;
}

/* CONTENEDOR GENERAL */

.main-container {
    max-width: 1900px;
    margin: auto;
    padding: 22px;
}

.hero-banner {
    background: linear-gradient(
      120deg,
      #173B5B,
      #2B5C81
    );
    color: white;
    border-radius: 12px;
    padding: 22px 28px;
    margin-bottom: 22px;
}

.hero-title {
    font-size: 25px;
    font-weight: 700;
    margin-bottom: 6px;
}

.hero-subtitle {
    font-size: 14px;
    color: #D5E3EE;
}

.hero-tag {
    display: inline-block;
    background: rgba(255,255,255,0.15);
    color: white;
    border-radius: 5px;
    padding: 5px 10px;
    font-size: 11px;
    margin-top: 10px;
}

/* PANELES */

.panel-white {
    background: white;
    border: 1px solid #E4E8ED;
    border-radius: 11px;
    padding: 18px;
    margin-bottom: 18px;
    box-shadow: 0 3px 12px rgba(31,51,73,0.05);
}

.panel-title {
    font-size: 16px;
    font-weight: 700;
    color: #234B70;
    margin-bottom: 15px;
    padding-bottom: 12px;
    border-bottom: 1px solid #E5E9EF;
}

.section-heading {
    color: #234B70;
    font-size: 18px;
    font-weight: 700;
    margin-bottom: 15px;
}

.species-box {
    background: #EDF5EF;
    border: 1px solid #DDE9E0;
    border-radius: 8px;
    padding: 13px;
    margin-bottom: 18px;
}

.species-name {
    font-size: 17px;
    font-weight: 600;
    font-style: italic;
    color: #31805B;
}

.species-detail {
    font-size: 11px;
    color: #758378;
    margin-top: 5px;
}

.control-label {
    font-weight: 600;
    font-size: 13px;
    color: #34495E;
}

.form-control,
.selectize-input {
    border-radius: 7px !important;
    border-color: #D8E0E8 !important;
}

/* TARJETAS DE CARBONO */

.carbon-card {
    background: white;
    border: 1px solid #E3E7EB;
    border-radius: 10px;
    padding: 12px 15px;
    min-height: 126px;
    margin-bottom: 11px;
    box-shadow: 0 3px 9px rgba(31,51,73,0.04);
    transition: transform 0.2s ease;
}

.carbon-card:hover {
    transform: translateY(-2px);
}

.carbon-header {
    display: flex;
    align-items: center;
    gap: 10px;
    margin-bottom: 7px;
}

.carbon-icon {
    display: flex;
    align-items: center;
    justify-content: center;
    width: 34px;
    height: 34px;
    border-radius: 7px;
    flex-shrink: 0;
}

.carbon-title {
    font-size: 12px;
    font-weight: 600;
    color: #526373;
}

.carbon-value {
    font-size: 29px;
    font-weight: 750;
    line-height: 1.15;
}

.carbon-unit {
    font-size: 11px;
    color: #788692;
    margin-top: 3px;
}

.carbon-r2 {
    font-size: 10px;
    color: #788692;
    margin-top: 6px;
}

.total-card {
    background: #F9FCFF;
}

.total-card .carbon-value {
    font-size: 32px;
}

/* MENSAJES */

.info-box {
    background: #EDF4FA;
    border-left: 4px solid #4682B4;
    border-radius: 6px;
    padding: 11px;
    font-size: 12px;
    color: #34546F;
    margin-bottom: 12px;
}

.warning-box {
    background: #FFF4DE;
    border-left: 4px solid #D69A2D;
    border-radius: 6px;
    padding: 11px;
    font-size: 12px;
    color: #8A641D;
    margin-bottom: 12px;
}

.success-box {
    background: #EDF6EF;
    border-left: 4px solid #31805B;
    border-radius: 6px;
    padding: 11px;
    font-size: 12px;
    color: #39754C;
    margin-bottom: 12px;
}

/* VISOR CARTOGRAFICO */

.map-panel {
    padding: 14px;
}

.map-container {
    border: 1px solid #DCE4EB;
    border-radius: 9px;
    overflow: hidden;
}

.map-instruction {
    color: #657789;
    font-size: 12px;
    margin: 10px 0;
    line-height: 1.5;
}

.map-selection {
    display: flex;
    align-items: center;
    gap: 9px;
    background: #F2F6F9;
    border: 1px solid #DDE6ED;
    border-radius: 7px;
    padding: 12px;
    font-size: 13px;
    margin-top: 12px;
}

.soil-color-dot {
    display: inline-block;
    width: 13px;
    height: 13px;
    border-radius: 3px;
    flex-shrink: 0;
}

.leaflet-container {
    background: #E5ECF1;
    font-family: Arial, sans-serif;
}

.leaflet-control-layers {
    border-radius: 6px !important;
}

.leaflet-tooltip {
    font-size: 12px;
    font-weight: 600;
}

.map-legend {
    background: rgba(255,255,255,0.96);
    padding: 10px 12px;
    border-radius: 6px;
    box-shadow: 0 1px 7px rgba(0,0,0,0.25);
    color: #34495E;
    font-size: 12px;
    line-height: 21px;
}

.map-legend i {
    display: inline-block;
    width: 13px;
    height: 13px;
    margin-right: 7px;
    vertical-align: middle;
    border-radius: 2px;
}

/* OTROS ELEMENTOS */

.reference-text {
    font-size: 12px;
    color: #748391;
    line-height: 1.7;
}

.footer-app {
    text-align: center;
    color: #8996A2;
    font-size: 11px;
    padding: 20px;
    border-top: 1px solid #DDE3E9;
    margin-top: 20px;
}

.irs-bar,
.irs-single {
    background: #31805B !important;
    border-color: #31805B !important;
}

.irs-handle {
    border-color: #31805B !important;
}

.btn-primary {
    background: #234B70;
    border-color: #234B70;
    border-radius: 7px;
}

@media (max-width: 1100px) {

    .institution-header {
        flex-direction: column;
        align-items: flex-start;
        gap: 16px;
    }

    .institution-logos {
        justify-content: flex-start;
        gap: 15px;
    }

    .institution-logo {
        max-height: 45px;
        max-width: 145px;
    }
}

@media (max-width: 768px) {

    .main-container {
        padding: 12px;
    }

    .institution-header {
        padding: 15px;
    }

    .institution-name {
        font-size: 27px;
    }

    .institution-logo {
        max-height: 38px;
        max-width: 115px;
    }
}

/* V1.2 - DISTRIBUCION COMPACTA Y RESPONSIVA */
.institution-header { padding: 10px 24px; gap: 16px; }
.institution-name { font-size: 34px; }
.institution-subtitle { font-size: 13px; margin-top: 3px; }
.institution-logos { gap: 24px; }
.institution-logo { max-height: 58px; max-width: 190px; }
.logo-udec { max-height: 65px; max-width: 140px; }
.logo-anid { max-height: 65px; max-width: 90px; }
.navbar { min-height: 40px; padding: 1px 20px; }
.navbar .nav-link { padding: 8px 16px !important; font-size: 13px; }
.main-container { max-width: 1600px; padding: 14px 20px; }
.hero-banner { padding: 13px 18px; margin-bottom: 14px; border-radius: 9px; }
.simulator-page .hero-banner { display: flex; align-items: center; justify-content: space-between; gap: 12px; }
.hero-title { font-size: 20px; margin-bottom: 3px; }
.hero-subtitle { font-size: 12px; }
.hero-tag { margin-top: 0; white-space: nowrap; }
.simulation-grid { display: grid; grid-template-columns: minmax(225px, .85fr) minmax(330px, 1.45fr) minmax(320px, 1.4fr); gap: 12px; align-items: stretch; }
.simulation-grid > *, .analysis-grid > *, .results-grid > * { min-width: 0; }
.panel-white { padding: 12px; margin-bottom: 12px; border-radius: 9px; }
.simulation-grid .panel-white { margin-bottom: 0; }
.panel-title { font-size: 14px; margin-bottom: 10px; padding-bottom: 8px; }
.input-panel { height: 100%; display: flex; flex-direction: column; }
@media (min-width: 1101px) {
  .input-panel { justify-content: space-between; gap: 4px; }
  .input-panel .species-box { padding: 12px 10px; }
  .input-panel .form-control, .input-panel .selectize-input { min-height: 38px; }
}
.species-box { display: flex; align-items: center; gap: 10px; padding: 8px; margin-bottom: 12px; }
.species-name { font-size: 15px; }
.species-detail { font-size: 10px; margin-top: 2px; }
.shiny-input-container { margin-bottom: 10px; }
.input-hint { margin-top: -5px; margin-bottom: 9px; font-size: 11px; }
.form-control, .selectize-input { font-size: 13px; }
.info-box, .warning-box, .success-box { padding: 8px 10px; margin-bottom: 8px; font-size: 11px; }
.source-inline { margin-top: 12px; padding-top: 9px; border-top: 1px solid #E5E9EF; }
.source-heading { font-size: 12px; font-weight: 700; color: #234B70; margin-bottom: 4px; }
.source-inline .reference-text br + br { display: none; }
.results-grid { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 8px; }
.carbon-card { min-height: 110px; height: 100%; padding: 9px 10px; margin: 0; border-radius: 8px; }
.carbon-header { gap: 6px; margin-bottom: 6px; }
.carbon-icon { width: 29px; height: 29px; }
.carbon-title { font-size: 11px; line-height: 1.25; }
.carbon-value, .total-card .carbon-value { font-size: 24px; }
.carbon-unit, .carbon-r2 { font-size: 10px; }
.carbon-r2 { margin-top: 4px; }
.chart-inline { margin-top: 10px; padding-top: 8px; border-top: 1px solid #E5E9EF; }
.minor-title { font-size: 12px; font-weight: 700; color: #234B70; }
.map-panel { display: flex; flex-direction: column; }
.map-container { position: relative; height: 350px; min-height: 350px; flex: 1 0 350px; }
.map-container #mapa_suelos { position: absolute; inset: 0; width: 100% !important; height: 100% !important; }
.map-instruction { font-size: 11px; margin: 0 0 8px; }
.map-selection { padding: 7px 9px; margin-top: 8px; font-size: 12px; }
.map-note { font-size: 10px; line-height: 1.4; margin-top: 6px; }
.map-legend { font-size: 11px; line-height: 17px; padding: 7px 9px; }
.simulation-notes { margin: 10px 0; }
.analysis-grid { display: grid; grid-template-columns: minmax(0, 1fr) minmax(0, 1.35fr); gap: 12px; align-items: stretch; }
.equation-note { margin-top: 8px; font-size: 11px; }
.apa-reference { padding-left: 1.5em; text-indent: -1.5em; line-height: 1.75; margin-bottom: 10px; overflow-wrap: anywhere; }
.reference-card { max-width: 1100px; }
.footer-app { padding: 12px; margin-top: 8px; }
@media (max-width: 1100px) {
  .institution-header { flex-direction: row; align-items: center; flex-wrap: wrap; }
  .institution-logos { justify-content: flex-end; }
  .institution-logo { max-height: 45px; max-width: 145px; }
  .simulation-grid { grid-template-columns: minmax(220px, .85fr) minmax(0, 1.4fr); }
  .simulation-grid .map-panel { grid-column: 1 / -1; }
  .map-container { flex: none; height: 330px; min-height: 0; }
  .analysis-grid { grid-template-columns: minmax(0, 1fr); }
}
@media (max-width: 600px) {
  .main-container { padding: 10px; }
  .institution-header { padding: 10px 12px; }
  .institution-logos { width: 100%; justify-content: flex-start; gap: 10px; }
  .institution-logo { max-height: 32px; max-width: 100px; }
  .institution-name { font-size: 25px; }
  .simulation-grid { grid-template-columns: minmax(0, 1fr); }
  .simulation-grid .map-panel { grid-column: auto; }
  .simulator-page .hero-banner { flex-direction: column; align-items: flex-start; gap: 7px; }
  .hero-title { font-size: 17px; }
  .map-container { height: 310px; }
}
@media (max-width: 360px) { .results-grid { grid-template-columns: minmax(0, 1fr); } }

/* V1.5: jerarquia institucional y porcentajes */
.primary-institutions, .associated-logos { display:flex; align-items:center; gap:18px; flex-wrap:wrap; }
.primary-institutions .institution-logo { max-height:64px; max-width:210px; }
.associated-institutions { border-left:1px solid #dce4eb; padding-left:16px; }
.associated-label { font-size:10px; color:#647587; margin-bottom:4px; }
.associated-logos .institution-logo { max-height:36px; max-width:125px; }
.carbon-percent { font-size:.58em; font-weight:600; white-space:nowrap; }
.percentage-note { font-size:10px; margin-top:6px; }
.project-stages { display:grid; grid-template-columns:repeat(3,minmax(0,1fr)); gap:12px; margin:12px 0; }
.project-stage { background:#f4f7fa; padding:14px; border-radius:8px; border-top:3px solid #31805B; }
@media(max-width:600px) {
  .primary-institutions .institution-logo { max-height:44px; max-width:145px; }
  .associated-institutions { border-left:0; padding-left:0; }
  .associated-logos .institution-logo { max-height:28px; max-width:100px; }
  .project-stages { grid-template-columns:1fr; }
}

/* V1.6: identidad visual de las dos instituciones principales */
.institution-header { gap: 20px; }
.institution-title { flex: 1 1 auto; min-width: 0; }
.institution-logos.primary-institutions { flex: 0 0 auto; gap: 28px; }
.primary-institutions .institution-logo { height: 62px; width: auto; max-height: 62px; max-width: 250px; object-fit: contain; }
.model-full-title { font-size: clamp(16px, 1.4vw, 23px); line-height: 1.32; font-weight: 500; overflow-wrap: normal; }
.model-full-title b { font-weight: 800; }
.hero-copy { min-width: 0; }
@media (max-width: 600px) {
  .institution-logos.primary-institutions { flex: 1 1 100%; gap: 16px; }
  .primary-institutions .institution-logo { height: 42px; max-height: 42px; max-width: 44vw; }
  .model-full-title { font-size: 16px; }
}


/* Equipo e instituciones: diseño adaptable */
.institution-name sup { font-size:60%; vertical-align:super; line-height:0; position:static; }
.people-grid { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:12px; }
.people-grid.leaders { grid-template-columns:repeat(2,minmax(0,1fr)); max-width:760px; margin:auto; }
.people-grid.collaborators { grid-template-columns:repeat(6,minmax(0,1fr)); }
.person-card { text-align:center; border:1px solid #e3e8ed; border-radius:9px; padding:14px 8px; background:#fff; min-width:0; }
.person-photo { width:100px; height:100px; object-fit:cover; border-radius:50%; display:block; margin:0 auto 10px; }
.leaders .person-photo { width:124px; height:124px; }
.collaborators .person-photo { width:86px; height:86px; }
.person-name { font-size:15px; font-weight:700; color:#234B70; }
.person-role { font-size:13px; font-weight:600; color:#31805B; }
.person-affiliation, .person-email { font-size:12px; overflow-wrap:anywhere; }
.credits-grid { display:grid; grid-template-columns:repeat(3,minmax(0,1fr)); gap:14px; font-size:12px; }
.credit-person { display:flex; align-items:center; gap:12px; min-width:0; padding:10px 12px; border:1px solid #e3e8ed; border-radius:8px; }
.credit-photo { width:64px; height:64px; flex:0 0 64px; object-fit:cover; border-radius:50%; }
.credit-copy { min-width:0; overflow-wrap:anywhere; }
.credit-task { color:#234B70; font-weight:600; font-size:12px; margin-bottom:4px; }
.credit-name { font-weight:700; font-size:14px; }
.credit-role { color:#647587; font-size:12px; }
.logo-grid { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:14px; }
.logo-grid.main-logos { grid-template-columns:repeat(2,minmax(0,1fr)); max-width:760px; margin:auto; }
.logo-tile { border:1px solid #e3e8ed; border-radius:8px; padding:14px; text-align:center; background:white; min-width:0; display:flex; flex-direction:column; align-items:center; justify-content:center; gap:10px; }
.logo-frame { width:100%; height:100px; display:flex; align-items:center; justify-content:center; }
.logo-frame img { display:block; width:100%; height:100%; max-width:230px; object-fit:contain; }
.main-logos .logo-frame { height:112px; }
.main-logos .logo-frame img { max-width:300px; }
.logo-frame.logo-anid-large { height:126px; }
.logo-frame.logo-anid-large img { max-width:180px; }
.logo-grid .logo-frame:not(.logo-anid-large) { flex-shrink:0; }
.logo-label { min-height:2.7em; display:flex; align-items:center; justify-content:center; }
.logo-grid .logo-tile:has(.logo-frame) { justify-content:flex-start; }
.logo-tile p { margin:0 0 6px; }
@media(max-width:1000px) { .credits-grid { grid-template-columns:repeat(2,minmax(0,1fr)); } }
@media(max-width:600px) { .logo-frame { height:80px; } .main-logos .logo-frame { height:85px; } .logo-frame.logo-anid-large { height:100px; } }
.logo-tile .logo-label { font-size:12px; color:#526373; }
.cpf-image { display:block; width:100%; max-width:900px; height:auto; margin:16px auto 0; }
@media(max-width:1000px) { .people-grid.collaborators { grid-template-columns:repeat(3,minmax(0,1fr)); } .logo-grid { grid-template-columns:repeat(3,minmax(0,1fr)); } }
@media(max-width:600px) { .people-grid, .people-grid.collaborators, .logo-grid { grid-template-columns:repeat(2,minmax(0,1fr)); } .people-grid.leaders, .credits-grid { grid-template-columns:1fr; } .person-photo { width:80px; height:80px; } .person-name { font-size:13px; } }

"


# ============================================================
# 10. ENCABEZADO INSTITUCIONAL
# ============================================================

# Diccionario y etiquetas multilingües (ES / EN-US / PT-BR)
diccionario_modscs <- list(
  "ANID Doctorado" = c(en = "ANID Doctoral Fellowship", pt = "ANID Doutorado"),
  "Simulador" = c(en = "Simulator", pt = "Simulador"),
  "El proyecto" = c(en = "The project", pt = "O projeto"),
  "Metodología" = c(en = "Methodology", pt = "Metodologia"),
  "Referencias científicas" = c(en = "Scientific references", pt = "Referências científicas"),
  "Equipo de trabajo" = c(en = "Research team", pt = "Equipe de trabalho"),
  "Entidades y agradecimientos" = c(en = "Institutions and acknowledgments", pt = "Instituições e agradecimentos"),
  "Estimación de existencias de carbono en " = c(en = "Estimation of carbon stocks in ", pt = "Estimativa dos estoques de carbono em "),
  " en edad de cosecha." = c(en = " at harvest age.", pt = " em idade de colheita."),
  " Zona centro-sur de Chile" = c(en = " South-central Chile", pt = " Centro-sul do Chile"),
  " Parámetros de simulación" = c(en = " Simulation parameters", pt = " Parâmetros de simulação"),
  "Plantaciones en edad de cosecha" = c(en = "Plantations at harvest age", pt = "Plantios em idade de colheita"),
  "Tipo de suelo" = c(en = "Soil type", pt = "Tipo de solo"),
  "Seleccione el suelo en la lista o en el mapa." = c(en = "Select the soil type from the list or map.", pt = "Selecione o tipo de solo na lista ou no mapa."),
  "Volumen forestal (m³/ha)" = c(en = "Stand volume (m³/ha)", pt = "Volume do povoamento (m³/ha)"),
  "Ajustar volumen" = c(en = "Adjust volume", pt = "Ajustar volume"),
  "Restablecer parámetros" = c(en = "Reset parameters", pt = "Restaurar parâmetros"),
  " Resultados de la simulación" = c(en = " Simulation results", pt = " Resultados da simulação"),
  "Porcentajes respecto al carbono total estimado." = c(en = "Percentages relative to estimated total carbon.", pt = "Percentuais em relação ao carbono total estimado."),
  "Carbono por compartimento" = c(en = "Carbon by pool", pt = "Carbono por compartimento"),
  " Visor cartográfico de suelos" = c(en = " Soil map viewer", pt = " Visor cartográfico de solos"),
  "Haga clic sobre un polígono para seleccionar el grupo de suelo." = c(en = "Click a polygon to select the soil group.", pt = "Clique em um polígono para selecionar o grupo de solo."),
  "Cartografía preliminar de referencia. No determina el volumen forestal ni confirma la presencia de plantaciones." = c(en = "Preliminary reference map. It does not determine stand volume or confirm the presence of plantations.", pt = "Cartografia preliminar de referência. Não determina o volume do povoamento nem confirma a presença de plantios."),
  " Volumen y carbono total" = c(en = " Stand volume and total carbon", pt = " Volume do povoamento e carbono total"),
  " Modelos predictivos utilizados" = c(en = " Predictive models used", pt = " Modelos preditivos utilizados"),
  "Las regresiones son independientes; la suma de los compartimentos puede diferir del carbono total estimado." = c(en = "The regressions are independent; the sum of the pools may differ from estimated total carbon.", pt = "As regressões são independentes; a soma dos compartimentos pode diferir do carbono total estimado."),
  "Contexto del proyecto" = c(en = "Project background", pt = "Contexto do projeto"),
  "La información generada en proyectos previos de CENAMAD constituye la base científica para avanzar desde el desarrollo y calibración de modelos hacia su validación y operacionalización. El proyecto aborda la necesidad de modelos robustos de secuestro de carbono, su validación y su transferencia a los usuarios." = c(en = "Information generated in previous CENAMAD projects provides the scientific basis for moving from model development and calibration to validation and operational implementation. The project addresses the need for robust carbon sequestration models, their validation, and their transfer to users.", pt = "As informações geradas em projetos anteriores do CENAMAD constituem a base científica para avançar do desenvolvimento e calibração de modelos para sua validação e operacionalização. O projeto aborda a necessidade de modelos robustos de sequestro de carbono, sua validação e transferência aos usuários."),
  "Objetivo general" = c(en = "General objective", pt = "Objetivo geral"),
  "Consolidar el modelo predictivo del secuestro de carbono de plantaciones de " = c(en = "Consolidate the predictive carbon sequestration model for ", pt = "Consolidar o modelo preditivo de sequestro de carbono de plantios de "),
  " en edad de cosecha y su aporte a la sustentabilidad productiva de suelos forestales (ModSCS²)." = c(en = " plantations at harvest age and their contribution to the productive sustainability of forest soils (ModSCS²).", pt = " em idade de colheita e sua contribuição para a sustentabilidade produtiva dos solos florestais (ModSCS²)."),
  "Objetivos específicos" = c(en = "Specific objectives", pt = "Objetivos específicos"),
  "Modelar el secuestro de carbono en plantaciones en edad de cosecha a lo largo de un gradiente de condiciones de suelo-sitio." = c(en = "Model carbon sequestration in plantations at harvest age across a gradient of soil and site conditions.", pt = "Modelar o sequestro de carbono em plantios em idade de colheita ao longo de um gradiente de condições de solo e sítio."),
  "Modelar el aporte de las plantaciones a la recuperación de materia orgánica y carbono en profundidad en suelos erosionados o degradados." = c(en = "Model the contribution of plantations to the recovery of organic matter and carbon at depth in eroded or degraded soils.", pt = "Modelar a contribuição dos plantios para a recuperação da matéria orgânica e do carbono em profundidade em solos erodidos ou degradados."),
  "Desarrollar una interfaz web de modelación del carbono secuestrado y su recuperación en suelos erosionados." = c(en = "Develop a web interface for modeling sequestered carbon and its recovery in eroded soils.", pt = "Desenvolver uma interface web para modelar o carbono sequestrado e sua recuperação em solos erodidos."),
  "Plan de trabajo" = c(en = "Work plan", pt = "Plano de trabalho"),
  "Completar muestreos en plantaciones según tipo de suelo, gradiente de productividad y sitios del centro-sur de Chile." = c(en = "Complete sampling in plantations by soil type, productivity gradient, and sites in south-central Chile.", pt = "Completar as amostragens em plantios por tipo de solo, gradiente de produtividade e sítios do centro-sul do Chile."),
  "Integrar información de suelos erosionados y degradados, bosque nativo/AAVC y gradientes de productividad." = c(en = "Integrate information on eroded and degraded soils, native forests/high conservation value areas (HCVA), and productivity gradients.", pt = "Integrar informações de solos erodidos e degradados, florestas nativas/áreas de alto valor de conservação (AAVC) e gradientes de produtividade."),
  "Desarrollar una interfaz web operativa para estimar y comparar carbono y evaluar el aporte a la recuperación de suelos." = c(en = "Develop an operational web interface to estimate and compare carbon and evaluate contributions to soil recovery.", pt = "Desenvolver uma interface web operacional para estimar e comparar carbono e avaliar a contribuição para a recuperação dos solos."),
  "Alcance actual: el simulador estima existencias de carbono en cuatro grupos de suelo. La validación y los modelos de recuperación de suelos erosionados forman parte de los objetivos del proyecto y no se presentan como funcionalidades ya implementadas." = c(en = "Current scope: the simulator estimates carbon stocks in four soil groups. Validation and models of eroded soil recovery are project objectives and are not presented as implemented features.", pt = "Escopo atual: o simulador estima estoques de carbono em quatro grupos de solos. A validação e os modelos de recuperação de solos erodidos fazem parte dos objetivos do projeto e não são apresentados como funcionalidades já implementadas."),
  "Metodología de estimación" = c(en = "Estimation methodology", pt = "Metodologia de estimativa"),
  "Fundamentos científicos y modelos predictivos." = c(en = "Scientific foundations and predictive models.", pt = "Fundamentos científicos e modelos preditivos."),
  "1. Objetivo de la herramienta" = c(en = "1. Purpose of the tool", pt = "1. Objetivo da ferramenta"),
  "2. Variables de entrada" = c(en = "2. Input variables", pt = "2. Variáveis de entrada"),
  "3. Variables de respuesta" = c(en = "3. Response variables", pt = "3. Variáveis de resposta"),
  "Carbono total." = c(en = "Total carbon.", pt = "Carbono total."),
  "Carbono orgánico del suelo (0–100 cm)." = c(en = "Soil organic carbon (0–100 cm).", pt = "Carbono orgânico do solo (0–100 cm)."),
  "Carbono en biomasa total." = c(en = "Total biomass carbon.", pt = "Carbono na biomassa total."),
  "Carbono del piso forestal." = c(en = "Forest floor carbon.", pt = "Carbono na serapilheira."),
  "Todas las estimaciones se expresan en " = c(en = "All estimates are expressed in ", pt = "Todas as estimativas são expressas em "),
  "4. Ecuaciones predictivas" = c(en = "4. Predictive equations", pt = "4. Equações preditivas"),
  "C: carbono estimado (Mg C/ha)." = c(en = "C: estimated carbon (Mg C/ha).", pt = "C: carbono estimado (Mg C/ha)."),
  "a: intercepto del modelo." = c(en = "a: model intercept.", pt = "a: intercepto do modelo."),
  "b: pendiente del modelo." = c(en = "b: model slope.", pt = "b: inclinação do modelo."),
  "V: volumen forestal (m³/ha)." = c(en = "V: stand volume (m³/ha).", pt = "V: volume do povoamento (m³/ha)."),
  "5. Componente cartográfico" = c(en = "5. Mapping component", pt = "5. Componente cartográfico"),
  "6. Consideraciones y limitaciones" = c(en = "6. Considerations and limitations", pt = "6. Considerações e limitações"),
  "Los resultados NA indican que no hay una estimación disponible." = c(en = "NA results indicate that no estimate is available.", pt = "Resultados NA indicam que não há estimativa disponível."),
  "Publicaciones utilizadas para desarrollar ModSCS²." = c(en = "Publications used to develop ModSCS².", pt = "Publicações utilizadas para desenvolver o ModSCS²."),
  "Tipos de suelo: " = c(en = "Soil types: ", pt = "Tipos de solo: "),
  "Graníticos y metamórficos." = c(en = "Granitic and metamorphic soils.", pt = "Solos graníticos e metamórficos."),
  "Arenas y cenizas volcánicas recientes." = c(en = "Sandy soils and recent volcanic ash soils.", pt = "Solos arenosos e solos de cinzas vulcânicas recentes."),
  "Los modelos de biomasa total y piso forestal para arenas y trumaos son ajustes complementarios preliminares facilitados por Daniel Bozo (diciembre de 2026), basados en los datos de Bozo et al. (2024)." = c(en = "The total biomass and forest floor models for sandy soils and Trumaos are preliminary supplementary fits provided by Daniel Bozo (December 2026), based on data from Bozo et al. (2024).", pt = "Os modelos de biomassa total e serapilheira para solos arenosos e Trumaos são ajustes complementares preliminares fornecidos por Daniel Bozo (dezembro de 2026), com base nos dados de Bozo et al. (2024)."),
  "Equipo científico y colaboradores del proyecto ModSCS²" = c(en = "Scientific team and collaborators of the ModSCS² project", pt = "Equipe científica e colaboradores do projeto ModSCS²"),
  "Dirección del proyecto" = c(en = "Project leadership", pt = "Coordenação do projeto"),
  "Investigador principal" = c(en = "Principal investigator", pt = "Pesquisador principal"),
  "Jefe de proyecto" = c(en = "Project leader", pt = "Coordenador do projeto"),
  "Investigadores asociados" = c(en = "Associate researchers", pt = "Pesquisadores associados"),
  "Investigadores colaboradores" = c(en = "Collaborating researchers", pt = "Pesquisadores colaboradores"),
  "Desarrollo de la plataforma web de simulación de carbono" = c(en = "Development of the carbon simulation web platform", pt = "Desenvolvimento da plataforma web de simulação de carbono"),
  "Investigador asociado" = c(en = "Associate researcher", pt = "Pesquisador associado"),
  "Diseño y desarrollo web" = c(en = "Web design and development", pt = "Design e desenvolvimento web"),
  "Revisión y actualización científica" = c(en = "Scientific review and updates", pt = "Revisão e atualização científica"),
  "Colaboración institucional, financiamiento y apoyo al proyecto" = c(en = "Institutional collaboration, funding, and project support", pt = "Colaboração institucional, financiamento e apoio ao projeto"),
  "Instituciones principales" = c(en = "Lead institutions", pt = "Instituições principais"),
  "Entidades participantes" = c(en = "Participating organizations", pt = "Entidades participantes"),
  "Financiamiento y reconocimientos" = c(en = "Funding and acknowledgments", pt = "Financiamento e agradecimentos"),
  "Versión 1.0 · 2026" = c(en = "Version 1.0 · 2026", pt = "Versão 1.0 · 2026"),
  "Suelo activo:" = c(en = "Active soil:", pt = "Solo ativo:"),
  "Ingrese un volumen forestal válido mayor que cero." = c(en = "Enter a valid stand volume greater than zero.", pt = "Insira um volume do povoamento válido maior que zero."),
  "Carbono total" = c(en = "Total carbon", pt = "Carbono total"),
  "Carbono orgánico del suelo" = c(en = "Soil organic carbon", pt = "Carbono orgânico do solo"),
  "Carbono en biomasa total" = c(en = "Total biomass carbon", pt = "Carbono na biomassa total"),
  "Carbono del piso forestal" = c(en = "Forest floor carbon", pt = "Carbono na serapilheira"),
  "Carbono total estimado" = c(en = "Estimated total carbon", pt = "Carbono total estimado"),
  "Carbono orgánico del suelo (0–100 cm)" = c(en = "Soil organic carbon (0–100 cm)", pt = "Carbono orgânico do solo (0–100 cm)"),
  "Intervalo de referencia" = c(en = "Reference interval", pt = "Intervalo de referência"),
  "Medias de los sitios estudiados." = c(en = "Means of the study sites.", pt = "Médias dos sítios estudados."),
  " Advertencia: " = c(en = " Warning: ", pt = " Aviso: "),
  "Suelo" = c(en = "Soil", pt = "Solo"),
  "Biomasa" = c(en = "Biomass", pt = "Biomassa"),
  "Piso forestal" = c(en = "Forest floor", pt = "Serapilheira"),
  "<br>Carbono: " = c(en = "<br>Carbon: ", pt = "<br>Carbono: "),
  "Carbono (Mg C/ha)" = c(en = "Carbon (Mg C/ha)", pt = "Carbono (Mg C/ha)"),
  "Modelo predictivo" = c(en = "Predictive model", pt = "Modelo preditivo"),
  "Volumen: %{x:.1f} m³/ha" = c(en = "Volume: %{x:.1f} m³/ha", pt = "Volume: %{x:.1f} m³/ha"),
  "<br>Carbono: %{y:.2f} Mg C/ha" = c(en = "<br>Carbon: %{y:.2f} Mg C/ha", pt = "<br>Carbono: %{y:.2f} Mg C/ha"),
  "Fuera del intervalo" = c(en = "Outside reference interval", pt = "Fora do intervalo"),
  "Simulación actual" = c(en = "Current simulation", pt = "Simulação atual"),
  "<br>Volumen: %{x:.1f} m³/ha" = c(en = "<br>Volume: %{x:.1f} m³/ha", pt = "<br>Volume: %{x:.1f} m³/ha"),
  "Carbono total (Mg C/ha)" = c(en = "Total carbon (Mg C/ha)", pt = "Carbono total (Mg C/ha)"),
  "Compartimento" = c(en = "Carbon pool", pt = "Compartimento"),
  "Ecuación predictiva" = c(en = "Predictive equation", pt = "Equação preditiva"),
  "Carbono estimado" = c(en = "Estimated carbon", pt = "Carbono estimado"),
  "Unidad" = c(en = "Unit", pt = "Unidade"),
  "Fuente" = c(en = "Source", pt = "Fonte"),
  "No hay resultados disponibles" = c(en = "No results available", pt = "Não há resultados disponíveis"),
  "Modelo no disponible" = c(en = "Model unavailable", pt = "Modelo indisponível"),
  "Sin ecuación predictiva publicada" = c(en = "No published predictive equation", pt = "Sem equação preditiva publicada"),
  "No hay información cartográfica disponible." = c(en = "No map information available.", pt = "Não há informações cartográficas disponíveis."),
  "Arenas" = c(en = "Sandy soils", pt = "Solos arenosos"),
  "Trumaos" = c(en = "Trumaos", pt = "Trumaos"),
  "Graníticos" = c(en = "Granitic soils", pt = "Solos graníticos"),
  "Metamórficos" = c(en = "Metamorphic soils", pt = "Solos metamórficos"),
  "Tipos de suelo" = c(en = "Soil types", pt = "Tipos de solo"),
  "Suelo seleccionado" = c(en = "Selected soil", pt = "Solo selecionado"),
  "Imagen satelital" = c(en = "Satellite imagery", pt = "Imagem de satélite"),
  "Mapa de calles" = c(en = "Street map", pt = "Mapa de ruas"),
  "ModSCS² | Contexto y objetivos" = c(en = "ModSCS² | Background and objectives", pt = "ModSCS² | Contexto e objetivos"),
  "01 | Validar" = c(en = "01 | Validate", pt = "01 | Validar"),
  "02 | Consolidar" = c(en = "02 | Consolidate", pt = "02 | Consolidar"),
  "03 | Transferir" = c(en = "03 | Transfer", pt = "03 | Transferir"),
  "ModSCS² permite estimar las existencias de carbono en plantaciones de Pinus radiata en edad de cosecha, utilizando modelos de regresión publicados y ajustes complementarios para cuatro tipos de suelo representativos de la zona centro-sur de Chile." = c(en = "ModSCS² estimates carbon stocks in Pinus radiata plantations at harvest age using published regression models and supplementary fits for four representative soil types in south-central Chile.", pt = "O ModSCS² permite estimar os estoques de carbono em plantios de Pinus radiata em idade de colheita, utilizando modelos de regressão publicados e ajustes complementares para quatro tipos de solos representativos do centro-sul do Chile."),
  "Tipo de suelo: arenas, cenizas volcánicas recientes, graníticos y metamórficos." = c(en = "Soil type: sandy soils, recent volcanic ash soils, granitic and metamorphic soils.", pt = "Tipo de solo: arenosos, cinzas vulcânicas recentes, graníticos e metamórficos."),
  "Volumen forestal en pie con corteza en edad de cosecha, expresado en m³/ha." = c(en = "Standing stand volume over bark at harvest age, expressed in m³/ha.", pt = "Volume do povoamento em pé com casca em idade de colheita, expresso em m³/ha."),
  "Las estimaciones se calculan mediante modelos lineales con la siguiente estructura:" = c(en = "Estimates are calculated using linear models with the following structure:", pt = "As estimativas são calculadas por modelos lineares com a seguinte estrutura:"),
  "El visor permite explorar la distribución espacial de los cuatro grupos de suelo considerados en la plataforma." = c(en = "The viewer allows exploration of the spatial distribution of the four soil groups considered in the platform.", pt = "O visor permite explorar a distribuição espacial dos quatro grupos de solos considerados na plataforma."),
  "La selección de un polígono actualiza automáticamente el tipo de suelo empleado en las ecuaciones predictivas." = c(en = "Selecting a polygon automatically updates the soil type used in the predictive equations.", pt = "A seleção de um polígono atualiza automaticamente o tipo de solo utilizado nas equações preditivas."),
  "La cartografía utilizada en esta versión es preliminar y deberá validarse antes de su aplicación operacional." = c(en = "The mapping used in this version is preliminary and must be validated before operational use.", pt = "A cartografia utilizada nesta versão é preliminar e deverá ser validada antes de sua aplicação operacional."),
  "El volumen forestal debe ser ingresado manualmente por el usuario." = c(en = "Stand volume must be entered manually by the user.", pt = "O volume do povoamento deve ser inserido manualmente pelo usuário."),
  "Los modelos corresponden a plantaciones de Pinus radiata en edad de cosecha." = c(en = "The models correspond to Pinus radiata plantations at harvest age.", pt = "Os modelos correspondem a plantios de Pinus radiata em idade de colheita."),
  "Los intervalos de volumen corresponden a medias de los sitios estudiados y no a límites exactos de calibración." = c(en = "The volume intervals represent means of the study sites, not exact calibration limits.", pt = "Os intervalos de volume correspondem às médias dos sítios estudados e não aos limites exatos de calibração."),
  "El carbono total se calcula mediante su propia regresión. Los porcentajes se calculan respecto al carbono total estimado; por ello los compartimentos pueden no sumar 100 %." = c(en = "Total carbon is calculated using its own regression. Percentages are calculated relative to estimated total carbon; therefore, the pools may not sum to 100%.", pt = "O carbono total é calculado por sua própria regressão. Os percentuais são calculados em relação ao carbono total estimado; por isso, os compartimentos podem não somar 100%."),
  "El volumen ingresado se encuentra fuera del intervalo de medias de los sitios estudiados. Interprete los resultados con precaución." = c(en = "The entered volume is outside the range of study site means. Interpret the results with caution.", pt = "O volume inserido está fora do intervalo das médias dos sítios estudados. Interprete os resultados com cautela."),
  " El volumen ingresado está dentro del intervalo de medias de los sitios estudiados." = c(en = " The entered volume is within the range of study site means.", pt = " O volume inserido está dentro do intervalo das médias dos sítios estudados."),
  "<b>MOD</b>ELO PREDICTIVO DE <b>S</b>ECUESTRO DE <b>C</b>ARBONO DE PLANTACIONES DE <i>PINUS RADIATA</i> Y <b>S</b>USTENTABILIDAD PRODUCTIVA DE <b>S</b>UELOS FORESTALES" = c(en = "<b>PREDICTIVE MODEL</b> OF CARBON SEQUESTRATION IN <i>PINUS RADIATA</i> PLANTATIONS AND PRODUCTIVE SUSTAINABILITY OF FOREST SOILS", pt = "<b>MODELO PREDITIVO</b> DE SEQUESTRO DE CARBONO EM PLANTIOS DE <i>PINUS RADIATA</i> E SUSTENTABILIDADE PRODUTIVA DOS SOLOS FLORESTAIS")
)
traducir <- function(texto, idioma = "es") {
  if (idioma == "es") return(texto)
  vapply(texto, function(x) {
    if (is.na(x) || !x %in% names(diccionario_modscs)) return(x)
    unname(diccionario_modscs[[x]][idioma])
  }, character(1), USE.NAMES = FALSE)
}
txt <- function(texto, html = FALSE) {
  tags$span(`data-modscs-text` = texto, `data-modscs-html` = if (html) "true" else NULL,
            if (html) HTML(texto) else texto)
}
banderas_modscs <- div(id = "modscs-flags", role = "group", `aria-label` = "Idioma / Language / Idioma",
                       tags$button(type = "button", class = "modscs-lang", `data-modscs-lang` = "es", `aria-pressed` = "true", title = "Español", `aria-label` = "Español", HTML('<svg viewBox="0 0 30 20" aria-hidden="true"><path fill="#AA151B" d="M0 0h30v20H0z"/><path fill="#F1BF00" d="M0 5h30v10H0z"/><path fill="#AA151B" d="M8 8h3v5H8z"/></svg>'), "ES"),
                       tags$button(type = "button", class = "modscs-lang", `data-modscs-lang` = "en", `aria-pressed` = "false", title = "English", `aria-label` = "English", HTML('<svg viewBox="0 0 30 20" aria-hidden="true"><path fill="#012169" d="M0 0h30v20H0z"/><path stroke="white" stroke-width="4" d="M0 0l30 20M30 0L0 20"/><path stroke="#C8102E" stroke-width="1.5" d="M0 0l30 20M30 0L0 20"/><path stroke="white" stroke-width="7" d="M15 0v20M0 10h30"/><path stroke="#C8102E" stroke-width="4" d="M15 0v20M0 10h30"/></svg>'), "EN"),
                       tags$button(type = "button", class = "modscs-lang", `data-modscs-lang` = "pt", `aria-pressed` = "false", title = "Português (Brasil)", `aria-label` = "Português (Brasil)", HTML('<svg viewBox="0 0 30 20" aria-hidden="true"><path fill="#009C3B" d="M0 0h30v20H0z"/><path fill="#FFDF00" d="M15 2l12 8-12 8-12-8z"/><circle fill="#002776" cx="15" cy="10" r="5"/><path stroke="white" stroke-width="1.1" fill="none" d="M10.4 9q5-1 9 3"/></svg>'), "PT")
)

js_modscs <- "(function(){\n  var lang='es';\n  var dict={\"Simulador\": {\"en\": \"Simulator\", \"pt\": \"Simulador\"}, \"El proyecto\": {\"en\": \"The project\", \"pt\": \"O projeto\"}, \"Metodología\": {\"en\": \"Methodology\", \"pt\": \"Metodologia\"}, \"Referencias científicas\": {\"en\": \"Scientific references\", \"pt\": \"Referências científicas\"}, \"Equipo de trabajo\": {\"en\": \"Research team\", \"pt\": \"Equipe de trabalho\"}, \"Entidades y agradecimientos\": {\"en\": \"Institutions and acknowledgments\", \"pt\": \"Instituições e agradecimentos\"}, \"Estimación de existencias de carbono en \": {\"en\": \"Estimation of carbon stocks in \", \"pt\": \"Estimativa dos estoques de carbono em \"}, \" en edad de cosecha.\": {\"en\": \" at harvest age.\", \"pt\": \" em idade de colheita.\"}, \" Zona centro-sur de Chile\": {\"en\": \" South-central Chile\", \"pt\": \" Centro-sul do Chile\"}, \" Parámetros de simulación\": {\"en\": \" Simulation parameters\", \"pt\": \" Parâmetros de simulação\"}, \"Plantaciones en edad de cosecha\": {\"en\": \"Plantations at harvest age\", \"pt\": \"Plantios em idade de colheita\"}, \"Tipo de suelo\": {\"en\": \"Soil type\", \"pt\": \"Tipo de solo\"}, \"Seleccione el suelo en la lista o en el mapa.\": {\"en\": \"Select the soil type from the list or map.\", \"pt\": \"Selecione o tipo de solo na lista ou no mapa.\"}, \"Volumen forestal (m³/ha)\": {\"en\": \"Stand volume (m³/ha)\", \"pt\": \"Volume do povoamento (m³/ha)\"}, \"Ajustar volumen\": {\"en\": \"Adjust volume\", \"pt\": \"Ajustar volume\"}, \"Restablecer parámetros\": {\"en\": \"Reset parameters\", \"pt\": \"Restaurar parâmetros\"}, \" Resultados de la simulación\": {\"en\": \" Simulation results\", \"pt\": \" Resultados da simulação\"}, \"Porcentajes respecto al carbono total estimado.\": {\"en\": \"Percentages relative to estimated total carbon.\", \"pt\": \"Percentuais em relação ao carbono total estimado.\"}, \"Carbono por compartimento\": {\"en\": \"Carbon by pool\", \"pt\": \"Carbono por compartimento\"}, \" Visor cartográfico de suelos\": {\"en\": \" Soil map viewer\", \"pt\": \" Visor cartográfico de solos\"}, \"Haga clic sobre un polígono para seleccionar el grupo de suelo.\": {\"en\": \"Click a polygon to select the soil group.\", \"pt\": \"Clique em um polígono para selecionar o grupo de solo.\"}, \"Cartografía preliminar de referencia. No determina el volumen forestal ni confirma la presencia de plantaciones.\": {\"en\": \"Preliminary reference map. It does not determine stand volume or confirm the presence of plantations.\", \"pt\": \"Cartografia preliminar de referência. Não determina o volume do povoamento nem confirma a presença de plantios.\"}, \" Volumen y carbono total\": {\"en\": \" Stand volume and total carbon\", \"pt\": \" Volume do povoamento e carbono total\"}, \" Modelos predictivos utilizados\": {\"en\": \" Predictive models used\", \"pt\": \" Modelos preditivos utilizados\"}, \"Las regresiones son independientes; la suma de los compartimentos puede diferir del carbono total estimado.\": {\"en\": \"The regressions are independent; the sum of the pools may differ from estimated total carbon.\", \"pt\": \"As regressões são independentes; a soma dos compartimentos pode diferir do carbono total estimado.\"}, \"Contexto del proyecto\": {\"en\": \"Project background\", \"pt\": \"Contexto do projeto\"}, \"La información generada en proyectos previos de CENAMAD constituye la base científica para avanzar desde el desarrollo y calibración de modelos hacia su validación y operacionalización. El proyecto aborda la necesidad de modelos robustos de secuestro de carbono, su validación y su transferencia a los usuarios.\": {\"en\": \"Information generated in previous CENAMAD projects provides the scientific basis for moving from model development and calibration to validation and operational implementation. The project addresses the need for robust carbon sequestration models, their validation, and their transfer to users.\", \"pt\": \"As informações geradas em projetos anteriores do CENAMAD constituem a base científica para avançar do desenvolvimento e calibração de modelos para sua validação e operacionalização. O projeto aborda a necessidade de modelos robustos de sequestro de carbono, sua validação e transferência aos usuários.\"}, \"Objetivo general\": {\"en\": \"General objective\", \"pt\": \"Objetivo geral\"}, \"Consolidar el modelo predictivo del secuestro de carbono de plantaciones de \": {\"en\": \"Consolidate the predictive carbon sequestration model for \", \"pt\": \"Consolidar o modelo preditivo de sequestro de carbono de plantios de \"}, \" en edad de cosecha y su aporte a la sustentabilidad productiva de suelos forestales (ModSCS²).\": {\"en\": \" plantations at harvest age and their contribution to the productive sustainability of forest soils (ModSCS²).\", \"pt\": \" em idade de colheita e sua contribuição para a sustentabilidade produtiva dos solos florestais (ModSCS²).\"}, \"Objetivos específicos\": {\"en\": \"Specific objectives\", \"pt\": \"Objetivos específicos\"}, \"Modelar el secuestro de carbono en plantaciones en edad de cosecha a lo largo de un gradiente de condiciones de suelo-sitio.\": {\"en\": \"Model carbon sequestration in plantations at harvest age across a gradient of soil and site conditions.\", \"pt\": \"Modelar o sequestro de carbono em plantios em idade de colheita ao longo de um gradiente de condições de solo e sítio.\"}, \"Modelar el aporte de las plantaciones a la recuperación de materia orgánica y carbono en profundidad en suelos erosionados o degradados.\": {\"en\": \"Model the contribution of plantations to the recovery of organic matter and carbon at depth in eroded or degraded soils.\", \"pt\": \"Modelar a contribuição dos plantios para a recuperação da matéria orgânica e do carbono em profundidade em solos erodidos ou degradados.\"}, \"Desarrollar una interfaz web de modelación del carbono secuestrado y su recuperación en suelos erosionados.\": {\"en\": \"Develop a web interface for modeling sequestered carbon and its recovery in eroded soils.\", \"pt\": \"Desenvolver uma interface web para modelar o carbono sequestrado e sua recuperação em solos erodidos.\"}, \"Plan de trabajo\": {\"en\": \"Work plan\", \"pt\": \"Plano de trabalho\"}, \"Completar muestreos en plantaciones según tipo de suelo, gradiente de productividad y sitios del centro-sur de Chile.\": {\"en\": \"Complete sampling in plantations by soil type, productivity gradient, and sites in south-central Chile.\", \"pt\": \"Completar as amostragens em plantios por tipo de solo, gradiente de produtividade e sítios do centro-sul do Chile.\"}, \"Integrar información de suelos erosionados y degradados, bosque nativo/AAVC y gradientes de productividad.\": {\"en\": \"Integrate information on eroded and degraded soils, native forests/high conservation value areas (HCVA), and productivity gradients.\", \"pt\": \"Integrar informações de solos erodidos e degradados, florestas nativas/áreas de alto valor de conservação (AAVC) e gradientes de produtividade.\"}, \"Desarrollar una interfaz web operativa para estimar y comparar carbono y evaluar el aporte a la recuperación de suelos.\": {\"en\": \"Develop an operational web interface to estimate and compare carbon and evaluate contributions to soil recovery.\", \"pt\": \"Desenvolver uma interface web operacional para estimar e comparar carbono e avaliar a contribuição para a recuperação dos solos.\"}, \"Alcance actual: el simulador estima existencias de carbono en cuatro grupos de suelo. La validación y los modelos de recuperación de suelos erosionados forman parte de los objetivos del proyecto y no se presentan como funcionalidades ya implementadas.\": {\"en\": \"Current scope: the simulator estimates carbon stocks in four soil groups. Validation and models of eroded soil recovery are project objectives and are not presented as implemented features.\", \"pt\": \"Escopo atual: o simulador estima estoques de carbono em quatro grupos de solos. A validação e os modelos de recuperação de solos erodidos fazem parte dos objetivos do projeto e não são apresentados como funcionalidades já implementadas.\"}, \"Metodología de estimación\": {\"en\": \"Estimation methodology\", \"pt\": \"Metodologia de estimativa\"}, \"Fundamentos científicos y modelos predictivos.\": {\"en\": \"Scientific foundations and predictive models.\", \"pt\": \"Fundamentos científicos e modelos preditivos.\"}, \"1. Objetivo de la herramienta\": {\"en\": \"1. Purpose of the tool\", \"pt\": \"1. Objetivo da ferramenta\"}, \"2. Variables de entrada\": {\"en\": \"2. Input variables\", \"pt\": \"2. Variáveis de entrada\"}, \"3. Variables de respuesta\": {\"en\": \"3. Response variables\", \"pt\": \"3. Variáveis de resposta\"}, \"Carbono total.\": {\"en\": \"Total carbon.\", \"pt\": \"Carbono total.\"}, \"Carbono orgánico del suelo (0–100 cm).\": {\"en\": \"Soil organic carbon (0–100 cm).\", \"pt\": \"Carbono orgânico do solo (0–100 cm).\"}, \"Carbono en biomasa total.\": {\"en\": \"Total biomass carbon.\", \"pt\": \"Carbono na biomassa total.\"}, \"Carbono del piso forestal.\": {\"en\": \"Forest floor carbon.\", \"pt\": \"Carbono na serapilheira.\"}, \"Todas las estimaciones se expresan en \": {\"en\": \"All estimates are expressed in \", \"pt\": \"Todas as estimativas são expressas em \"}, \"4. Ecuaciones predictivas\": {\"en\": \"4. Predictive equations\", \"pt\": \"4. Equações preditivas\"}, \"C: carbono estimado (Mg C/ha).\": {\"en\": \"C: estimated carbon (Mg C/ha).\", \"pt\": \"C: carbono estimado (Mg C/ha).\"}, \"a: intercepto del modelo.\": {\"en\": \"a: model intercept.\", \"pt\": \"a: intercepto do modelo.\"}, \"b: pendiente del modelo.\": {\"en\": \"b: model slope.\", \"pt\": \"b: inclinação do modelo.\"}, \"V: volumen forestal (m³/ha).\": {\"en\": \"V: stand volume (m³/ha).\", \"pt\": \"V: volume do povoamento (m³/ha).\"}, \"5. Componente cartográfico\": {\"en\": \"5. Mapping component\", \"pt\": \"5. Componente cartográfico\"}, \"6. Consideraciones y limitaciones\": {\"en\": \"6. Considerations and limitations\", \"pt\": \"6. Considerações e limitações\"}, \"Los resultados NA indican que no hay una estimación disponible.\": {\"en\": \"NA results indicate that no estimate is available.\", \"pt\": \"Resultados NA indicam que não há estimativa disponível.\"}, \"Publicaciones utilizadas para desarrollar ModSCS².\": {\"en\": \"Publications used to develop ModSCS².\", \"pt\": \"Publicações utilizadas para desenvolver o ModSCS².\"}, \"Tipos de suelo: \": {\"en\": \"Soil types: \", \"pt\": \"Tipos de solo: \"}, \"Graníticos y metamórficos.\": {\"en\": \"Granitic and metamorphic soils.\", \"pt\": \"Solos graníticos e metamórficos.\"}, \"Arenas y cenizas volcánicas recientes.\": {\"en\": \"Sandy soils and recent volcanic ash soils.\", \"pt\": \"Solos arenosos e solos de cinzas vulcânicas recentes.\"}, \"Los modelos de biomasa total y piso forestal para arenas y trumaos son ajustes complementarios preliminares facilitados por Daniel Bozo (diciembre de 2026), basados en los datos de Bozo et al. (2024).\": {\"en\": \"The total biomass and forest floor models for sandy soils and Trumaos are preliminary supplementary fits provided by Daniel Bozo (December 2026), based on data from Bozo et al. (2024).\", \"pt\": \"Os modelos de biomassa total e serapilheira para solos arenosos e Trumaos são ajustes complementares preliminares fornecidos por Daniel Bozo (dezembro de 2026), com base nos dados de Bozo et al. (2024).\"}, \"Equipo científico y colaboradores del proyecto ModSCS²\": {\"en\": \"Scientific team and collaborators of the ModSCS² project\", \"pt\": \"Equipe científica e colaboradores do projeto ModSCS²\"}, \"Dirección del proyecto\": {\"en\": \"Project leadership\", \"pt\": \"Coordenação do projeto\"}, \"Investigador principal\": {\"en\": \"Principal investigator\", \"pt\": \"Pesquisador principal\"}, \"Jefe de proyecto\": {\"en\": \"Project leader\", \"pt\": \"Coordenador do projeto\"}, \"Investigadores asociados\": {\"en\": \"Associate researchers\", \"pt\": \"Pesquisadores associados\"}, \"Investigadores colaboradores\": {\"en\": \"Collaborating researchers\", \"pt\": \"Pesquisadores colaboradores\"}, \"Desarrollo de la plataforma web de simulación de carbono\": {\"en\": \"Development of the carbon simulation web platform\", \"pt\": \"Desenvolvimento da plataforma web de simulação de carbono\"}, \"Investigador asociado\": {\"en\": \"Associate researcher\", \"pt\": \"Pesquisador associado\"}, \"Diseño y desarrollo web\": {\"en\": \"Web design and development\", \"pt\": \"Design e desenvolvimento web\"}, \"Revisión y actualización científica\": {\"en\": \"Scientific review and updates\", \"pt\": \"Revisão e atualização científica\"}, \"Colaboración institucional, financiamiento y apoyo al proyecto\": {\"en\": \"Institutional collaboration, funding, and project support\", \"pt\": \"Colaboração institucional, financiamento e apoio ao projeto\"}, \"Instituciones principales\": {\"en\": \"Lead institutions\", \"pt\": \"Instituições principais\"}, \"Entidades participantes\": {\"en\": \"Participating organizations\", \"pt\": \"Entidades participantes\"}, \"Financiamiento y reconocimientos\": {\"en\": \"Funding and acknowledgments\", \"pt\": \"Financiamento e agradecimentos\"}, \"Versión 1.0 · 2026\": {\"en\": \"Version 1.0 · 2026\", \"pt\": \"Versão 1.0 · 2026\"}, \"Suelo activo:\": {\"en\": \"Active soil:\", \"pt\": \"Solo ativo:\"}, \"Ingrese un volumen forestal válido mayor que cero.\": {\"en\": \"Enter a valid stand volume greater than zero.\", \"pt\": \"Insira um volume do povoamento válido maior que zero.\"}, \"Carbono total\": {\"en\": \"Total carbon\", \"pt\": \"Carbono total\"}, \"Carbono orgánico del suelo\": {\"en\": \"Soil organic carbon\", \"pt\": \"Carbono orgânico do solo\"}, \"Carbono en biomasa total\": {\"en\": \"Total biomass carbon\", \"pt\": \"Carbono na biomassa total\"}, \"Carbono del piso forestal\": {\"en\": \"Forest floor carbon\", \"pt\": \"Carbono na serapilheira\"}, \"Carbono total estimado\": {\"en\": \"Estimated total carbon\", \"pt\": \"Carbono total estimado\"}, \"Carbono orgánico del suelo (0–100 cm)\": {\"en\": \"Soil organic carbon (0–100 cm)\", \"pt\": \"Carbono orgânico do solo (0–100 cm)\"}, \"Intervalo de referencia\": {\"en\": \"Reference interval\", \"pt\": \"Intervalo de referência\"}, \"Medias de los sitios estudiados.\": {\"en\": \"Means of the study sites.\", \"pt\": \"Médias dos sítios estudados.\"}, \" Advertencia: \": {\"en\": \" Warning: \", \"pt\": \" Aviso: \"}, \"Suelo\": {\"en\": \"Soil\", \"pt\": \"Solo\"}, \"Biomasa\": {\"en\": \"Biomass\", \"pt\": \"Biomassa\"}, \"Piso forestal\": {\"en\": \"Forest floor\", \"pt\": \"Serapilheira\"}, \"<br>Carbono: \": {\"en\": \"<br>Carbon: \", \"pt\": \"<br>Carbono: \"}, \"Carbono (Mg C/ha)\": {\"en\": \"Carbon (Mg C/ha)\", \"pt\": \"Carbono (Mg C/ha)\"}, \"Modelo predictivo\": {\"en\": \"Predictive model\", \"pt\": \"Modelo preditivo\"}, \"Volumen: %{x:.1f} m³/ha\": {\"en\": \"Volume: %{x:.1f} m³/ha\", \"pt\": \"Volume: %{x:.1f} m³/ha\"}, \"<br>Carbono: %{y:.2f} Mg C/ha\": {\"en\": \"<br>Carbon: %{y:.2f} Mg C/ha\", \"pt\": \"<br>Carbono: %{y:.2f} Mg C/ha\"}, \"Fuera del intervalo\": {\"en\": \"Outside reference interval\", \"pt\": \"Fora do intervalo\"}, \"Simulación actual\": {\"en\": \"Current simulation\", \"pt\": \"Simulação atual\"}, \"<br>Volumen: %{x:.1f} m³/ha\": {\"en\": \"<br>Volume: %{x:.1f} m³/ha\", \"pt\": \"<br>Volume: %{x:.1f} m³/ha\"}, \"Carbono total (Mg C/ha)\": {\"en\": \"Total carbon (Mg C/ha)\", \"pt\": \"Carbono total (Mg C/ha)\"}, \"Compartimento\": {\"en\": \"Carbon pool\", \"pt\": \"Compartimento\"}, \"Ecuación predictiva\": {\"en\": \"Predictive equation\", \"pt\": \"Equação preditiva\"}, \"Carbono estimado\": {\"en\": \"Estimated carbon\", \"pt\": \"Carbono estimado\"}, \"Unidad\": {\"en\": \"Unit\", \"pt\": \"Unidade\"}, \"Fuente\": {\"en\": \"Source\", \"pt\": \"Fonte\"}, \"No hay resultados disponibles\": {\"en\": \"No results available\", \"pt\": \"Não há resultados disponíveis\"}, \"Modelo no disponible\": {\"en\": \"Model unavailable\", \"pt\": \"Modelo indisponível\"}, \"Sin ecuación predictiva publicada\": {\"en\": \"No published predictive equation\", \"pt\": \"Sem equação preditiva publicada\"}, \"No hay información cartográfica disponible.\": {\"en\": \"No map information available.\", \"pt\": \"Não há informações cartográficas disponíveis.\"}, \"Arenas\": {\"en\": \"Sandy soils\", \"pt\": \"Solos arenosos\"}, \"Trumaos\": {\"en\": \"Trumaos\", \"pt\": \"Trumaos\"}, \"Graníticos\": {\"en\": \"Granitic soils\", \"pt\": \"Solos graníticos\"}, \"Metamórficos\": {\"en\": \"Metamorphic soils\", \"pt\": \"Solos metamórficos\"}, \"Tipos de suelo\": {\"en\": \"Soil types\", \"pt\": \"Tipos de solo\"}, \"Suelo seleccionado\": {\"en\": \"Selected soil\", \"pt\": \"Solo selecionado\"}, \"Imagen satelital\": {\"en\": \"Satellite imagery\", \"pt\": \"Imagem de satélite\"}, \"Mapa de calles\": {\"en\": \"Street map\", \"pt\": \"Mapa de ruas\"}, \"ModSCS² | Contexto y objetivos\": {\"en\": \"ModSCS² | Background and objectives\", \"pt\": \"ModSCS² | Contexto e objetivos\"}, \"01 | Validar\": {\"en\": \"01 | Validate\", \"pt\": \"01 | Validar\"}, \"02 | Consolidar\": {\"en\": \"02 | Consolidate\", \"pt\": \"02 | Consolidar\"}, \"03 | Transferir\": {\"en\": \"03 | Transfer\", \"pt\": \"03 | Transferir\"}, \"ModSCS² permite estimar las existencias de carbono en plantaciones de Pinus radiata en edad de cosecha, utilizando modelos de regresión publicados y ajustes complementarios para cuatro tipos de suelo representativos de la zona centro-sur de Chile.\": {\"en\": \"ModSCS² estimates carbon stocks in Pinus radiata plantations at harvest age using published regression models and supplementary fits for four representative soil types in south-central Chile.\", \"pt\": \"O ModSCS² permite estimar os estoques de carbono em plantios de Pinus radiata em idade de colheita, utilizando modelos de regressão publicados e ajustes complementares para quatro tipos de solos representativos do centro-sul do Chile.\"}, \"Tipo de suelo: arenas, cenizas volcánicas recientes, graníticos y metamórficos.\": {\"en\": \"Soil type: sandy soils, recent volcanic ash soils, granitic and metamorphic soils.\", \"pt\": \"Tipo de solo: arenosos, cinzas vulcânicas recentes, graníticos e metamórficos.\"}, \"Volumen forestal en pie con corteza en edad de cosecha, expresado en m³/ha.\": {\"en\": \"Standing stand volume over bark at harvest age, expressed in m³/ha.\", \"pt\": \"Volume do povoamento em pé com casca em idade de colheita, expresso em m³/ha.\"}, \"Las estimaciones se calculan mediante modelos lineales con la siguiente estructura:\": {\"en\": \"Estimates are calculated using linear models with the following structure:\", \"pt\": \"As estimativas são calculadas por modelos lineares com a seguinte estrutura:\"}, \"El visor permite explorar la distribución espacial de los cuatro grupos de suelo considerados en la plataforma.\": {\"en\": \"The viewer allows exploration of the spatial distribution of the four soil groups considered in the platform.\", \"pt\": \"O visor permite explorar a distribuição espacial dos quatro grupos de solos considerados na plataforma.\"}, \"La selección de un polígono actualiza automáticamente el tipo de suelo empleado en las ecuaciones predictivas.\": {\"en\": \"Selecting a polygon automatically updates the soil type used in the predictive equations.\", \"pt\": \"A seleção de um polígono atualiza automaticamente o tipo de solo utilizado nas equações preditivas.\"}, \"La cartografía utilizada en esta versión es preliminar y deberá validarse antes de su aplicación operacional.\": {\"en\": \"The mapping used in this version is preliminary and must be validated before operational use.\", \"pt\": \"A cartografia utilizada nesta versão é preliminar e deverá ser validada antes de sua aplicação operacional.\"}, \"El volumen forestal debe ser ingresado manualmente por el usuario.\": {\"en\": \"Stand volume must be entered manually by the user.\", \"pt\": \"O volume do povoamento deve ser inserido manualmente pelo usuário.\"}, \"Los modelos corresponden a plantaciones de Pinus radiata en edad de cosecha.\": {\"en\": \"The models correspond to Pinus radiata plantations at harvest age.\", \"pt\": \"Os modelos correspondem a plantios de Pinus radiata em idade de colheita.\"}, \"Los intervalos de volumen corresponden a medias de los sitios estudiados y no a límites exactos de calibración.\": {\"en\": \"The volume intervals represent means of the study sites, not exact calibration limits.\", \"pt\": \"Os intervalos de volume correspondem às médias dos sítios estudados e não aos limites exatos de calibração.\"}, \"El carbono total se calcula mediante su propia regresión. Los porcentajes se calculan respecto al carbono total estimado; por ello los compartimentos pueden no sumar 100 %.\": {\"en\": \"Total carbon is calculated using its own regression. Percentages are calculated relative to estimated total carbon; therefore, the pools may not sum to 100%.\", \"pt\": \"O carbono total é calculado por sua própria regressão. Os percentuais são calculados em relação ao carbono total estimado; por isso, os compartimentos podem não somar 100%.\"}, \"El volumen ingresado se encuentra fuera del intervalo de medias de los sitios estudiados. Interprete los resultados con precaución.\": {\"en\": \"The entered volume is outside the range of study site means. Interpret the results with caution.\", \"pt\": \"O volume inserido está fora do intervalo das médias dos sítios estudados. Interprete os resultados com cautela.\"}, \" El volumen ingresado está dentro del intervalo de medias de los sitios estudiados.\": {\"en\": \" The entered volume is within the range of study site means.\", \"pt\": \" O volume inserido está dentro do intervalo das médias dos sítios estudados.\"}, \"<b>MOD</b>ELO PREDICTIVO DE <b>S</b>ECUESTRO DE <b>C</b>ARBONO DE PLANTACIONES DE <i>PINUS RADIATA</i> Y <b>S</b>USTENTABILIDAD PRODUCTIVA DE <b>S</b>UELOS FORESTALES\": {\"en\": \"<b>PREDICTIVE MODEL</b> OF CARBON SEQUESTRATION IN <i>PINUS RADIATA</i> PLANTATIONS AND PRODUCTIVE SUSTAINABILITY OF FOREST SOILS\", \"pt\": \"<b>MODELO PREDITIVO</b> DE SEQUESTRO DE CARBONO EM PLANTIOS DE <i>PINUS RADIATA</i> E SUSTENTABILIDADE PRODUTIVA DOS SOLOS FLORESTAIS\"}, \"ANID Doctorado\": {\"en\": \"ANID Doctoral Fellowship\", \"pt\": \"ANID Doutorado\"}};\n  window.modscsTranslate=function(es){return lang==='es'||!Object.prototype.hasOwnProperty.call(dict,es)?es:dict[es][lang];};\n  function translateUI(){\n    document.querySelectorAll('[data-modscs-text]').forEach(function(n){\n      var v=window.modscsTranslate(n.getAttribute('data-modscs-text'));\n      if(n.hasAttribute('data-modscs-html')) n.innerHTML=v; else n.textContent=v;\n    });\n    document.querySelectorAll('[data-modscs-lang]').forEach(function(n){n.setAttribute('aria-pressed',String(n.dataset.modscsLang===lang));});\n    document.documentElement.lang=lang==='pt'?'pt-BR':lang==='en'?'en-US':'es';\n  }\n  function mount(){\n    var nav=document.querySelector('.navbar .container-fluid, .navbar .container') || document.querySelector('.navbar');\n    var flags=document.getElementById('modscs-flags');\n    if(nav && flags && flags.parentNode!==nav) { nav.appendChild(flags); flags.hidden=false; }\n  }\n  document.addEventListener('click',function(e){\n    var b=e.target.closest('[data-modscs-lang]'); if(!b)return;\n    lang=b.dataset.modscsLang; translateUI();\n    document.dispatchEvent(new Event('modscs-language'));\n    if(window.Shiny && typeof Shiny.setInputValue==='function') Shiny.setInputValue('idioma_modscs',lang,{priority:'event'});\n  });\n  document.addEventListener('DOMContentLoaded',function(){mount();translateUI();});\n  if(window.jQuery) jQuery(document).on('shiny:connected',function(){mount();translateUI(); Shiny.setInputValue('idioma_modscs',lang,{priority:'event'});});\n})();"
nombre_modelo <- function() {
  txt("<b>MOD</b>ELO PREDICTIVO DE <b>S</b>ECUESTRO DE <b>C</b>ARBONO DE PLANTACIONES DE <i>PINUS RADIATA</i> Y <b>S</b>USTENTABILIDAD PRODUCTIVA DE <b>S</b>UELOS FORESTALES", html = TRUE)
}

encabezado_institucional <- div(
  class = "institution-header",
  div(class = "institution-title",
      div(class = "institution-name", HTML("ModSCS<sup>2</sup>")),
      div(class = "institution-subtitle", "CENAMAD · Universidad de Concepción")),
  div(class = "institution-logos primary-institutions",
      crear_logo(logo_cenamad, "CENAMAD", "logo-cenamad"),
      crear_logo(logo_udec, "Universidad de Concepción", "logo-udec"))
)


# ============================================================
# 11. INTERFAZ DE USUARIO
# ============================================================


# Recursos estáticos: rutas relativas a App/www.
correo_equipo <- function(mail) {
  tags$a(class = "person-email", href = paste0("mailto:", mail), mail)
}
persona <- function(archivo, nombre, institucion, cargo = NULL, mail = NULL) {
  div(class = "person-card",
      tags$img(class = "person-photo", src = paste0("equipo/", archivo, ".jpg"), alt = nombre),
      div(class = "person-name", nombre),
      if (!is.null(cargo)) div(class = "person-role", cargo),
      div(class = "person-affiliation", institucion),
      if (!is.null(mail)) correo_equipo(mail))
}
credito_persona <- function(archivo, nombre, cargo, tarea, mail) {
  div(class = "credit-person",
      tags$img(class = "credit-photo", src = paste0("equipo/", archivo, ".jpg"), alt = nombre),
      div(class = "credit-copy",
          div(class = "credit-task", tarea),
          div(class = "credit-name", nombre),
          div(class = "credit-role", cargo),
          correo_equipo(mail)))
}
logo_entidad <- function(archivo, nombre, principal = FALSE) {
  if (principal) {
    ruta <- if (archivo == "Logo_UdeC") logo_udec else logo_cenamad
  } else {
    candidatos <- paste0(archivo, c(".jpg", ".jpeg", ".png", ".svg", ".webp"))
    disponibles <- list.files(file.path("www", "instituciones"))
    indices <- match(tolower(candidatos), tolower(disponibles))
    indices <- indices[!is.na(indices)]
    ruta <- if (length(indices)) paste0("instituciones/", disponibles[indices[1]]) else NULL
  }
  div(class = "logo-tile",
      div(class = paste("logo-frame", if (archivo == "Logo_ANID") "logo-anid-large" else ""),
          if (!is.null(ruta)) tags$img(src = ruta, alt = nombre) else span(nombre)),
      div(class = "logo-label", nombre))
}

ui <- tagList(
  
  tags$head(
    tags$meta(
      name = "viewport",
      content = "width=device-width, initial-scale=1"
    ),
    
    tags$style(HTML("#modscs-flags { display:flex; align-items:center; gap:8px; margin-left:auto; padding:3px 8px; flex-shrink:0; } .modscs-lang { display:inline-flex; align-items:center; gap:5px; color:#fff; background:transparent; border:1px solid transparent; border-radius:5px; padding:4px 7px; font-size:12px; font-weight:600; cursor:pointer; } .modscs-lang svg { width:27px; height:18px; border-radius:2px; display:block; } .modscs-lang[aria-pressed=true], .modscs-lang:hover, .modscs-lang:focus-visible { background:rgba(255,255,255,.16); border-color:rgba(255,255,255,.55); } @media(max-width:991px){ #modscs-flags { margin-left:auto; justify-content:flex-end; order:1; } .navbar .navbar-collapse { order:2; } }")),
    tags$script(HTML(js_modscs)),
    tags$style(
      HTML(estilos_css)
    )
  ),
  
  encabezado_institucional,
  
  navbarPage(
    
    title = NULL,
    
    id = "menu_principal",
    
    theme = tema_modscs,
    
    windowTitle = "ModSCS² - CENAMAD / UdeC",
    
    
    # ========================================================
    # PESTANA 1. SIMULADOR
    # ========================================================
    
    tabPanel(
      
      title = txt("Simulador"), value = "Simulador",
      
      icon = icon("calculator"),
      
      div(
        class = "main-container simulator-page",
        div(class = "hero-banner",
            div(class = "hero-copy",
                div(class = "hero-title model-full-title", nombre_modelo()),
                div(class = "hero-subtitle", txt("Estimación de existencias de carbono en "), tags$i("Pinus radiata"), txt(" en edad de cosecha."))),
            div(class = "hero-tag", bs_icon("geo-alt"), txt(" Zona centro-sur de Chile"))),
        div(class = "simulation-grid",
            div(class = "input-column",
                div(class = "panel-white input-panel",
                    div(class = "panel-title", bs_icon("sliders"), txt(" Parámetros de simulación")),
                    div(class = "species-box", bs_icon("tree-fill", size = "1.3rem"),
                        div(div(class = "species-name", "Pinus radiata"),
                            div(class = "species-detail", txt("Plantaciones en edad de cosecha")))),
                    selectInput("tipo_suelo", "Tipo de suelo", choices = tipos_suelo, selected = "Graniticos", width = "100%"),
                    div(class = "reference-text input-hint", txt("Seleccione el suelo en la lista o en el mapa.")),
                    numericInput("volumen", "Volumen forestal (m³/ha)", value = 500, min = 1, step = 1, width = "100%"),
                    sliderInput("volumen_slider", "Ajustar volumen", min = 200, max = 800, value = 500, step = 1, sep = "", post = " m³/ha", width = "100%"),
                    uiOutput("rango_volumen"),
                    actionButton("restablecer", "Restablecer parámetros", icon = icon("rotate-left"), class = "btn-outline-secondary w-100"))),
            div(class = "results-column panel-white",
                div(class = "panel-title", bs_icon("bar-chart"), txt(" Resultados de la simulación")),
                div(class = "results-grid",
                    uiOutput("card_total"), uiOutput("card_suelo"),
                    uiOutput("card_biomasa"), uiOutput("card_piso")),
                div(class = "reference-text percentage-note", txt("Porcentajes respecto al carbono total estimado.")),
                div(class = "chart-inline",
                    div(class = "minor-title", txt("Carbono por compartimento")),
                    plotlyOutput("grafico_carbono", height = "220px"))),
            div(class = "panel-white map-panel",
                div(class = "panel-title", bs_icon("map"), txt(" Visor cartográfico de suelos")),
                div(class = "map-instruction", txt("Haga clic sobre un polígono para seleccionar el grupo de suelo.")),
                div(class = "map-container", leafletOutput("mapa_suelos", height = "100%")),
                uiOutput("suelo_seleccionado"),
                div(class = "reference-text map-note", txt("Cartografía preliminar de referencia. No determina el volumen forestal ni confirma la presencia de plantaciones.")))),
        div(class = "simulation-notes", uiOutput("advertencias")),
        div(class = "analysis-grid",
            div(class = "panel-white",
                div(class = "panel-title", bs_icon("graph-up"), txt(" Volumen y carbono total")),
                plotlyOutput("grafico_modelo", height = "270px")),
            div(class = "panel-white equation-panel",
                div(class = "panel-title", bs_icon("calculator"), txt(" Modelos predictivos utilizados")),
                DTOutput("tabla_ecuaciones"),
                div(class = "reference-text equation-note", txt("Las regresiones son independientes; la suma de los compartimentos puede diferir del carbono total estimado.")))),
        NULL
      )
    ),
    
    tabPanel(
      title = txt("El proyecto"), value = "El proyecto", icon = icon("info-circle"),
      div(class = "main-container",
          div(class = "hero-banner",
              div(class = "hero-title", txt("ModSCS² | Contexto y objetivos")),
              div(class = "hero-subtitle", "CENAMAD · Universidad de Concepción")),
          div(class = "panel-white",
              h3(txt("Contexto del proyecto")),
              p(txt("La información generada en proyectos previos de CENAMAD constituye la base científica para avanzar desde el desarrollo y calibración de modelos hacia su validación y operacionalización. El proyecto aborda la necesidad de modelos robustos de secuestro de carbono, su validación y su transferencia a los usuarios.")),
              h3(txt("Objetivo general")),
              p(txt("Consolidar el modelo predictivo del secuestro de carbono de plantaciones de "), tags$i("Pinus radiata"), txt(" en edad de cosecha y su aporte a la sustentabilidad productiva de suelos forestales (ModSCS²).")),
              h3(txt("Objetivos específicos")),
              tags$ul(
                tags$li(txt("Modelar el secuestro de carbono en plantaciones en edad de cosecha a lo largo de un gradiente de condiciones de suelo-sitio.")),
                tags$li(txt("Modelar el aporte de las plantaciones a la recuperación de materia orgánica y carbono en profundidad en suelos erosionados o degradados.")),
                tags$li(txt("Desarrollar una interfaz web de modelación del carbono secuestrado y su recuperación en suelos erosionados."))),
              h3(txt("Plan de trabajo")),
              div(class = "project-stages",
                  div(class = "project-stage", h4(txt("01 | Validar")), p(txt("Completar muestreos en plantaciones según tipo de suelo, gradiente de productividad y sitios del centro-sur de Chile."))),
                  div(class = "project-stage", h4(txt("02 | Consolidar")), p(txt("Integrar información de suelos erosionados y degradados, bosque nativo/AAVC y gradientes de productividad."))),
                  div(class = "project-stage", h4(txt("03 | Transferir")), p(txt("Desarrollar una interfaz web operativa para estimar y comparar carbono y evaluar el aporte a la recuperación de suelos.")))),
              p(class = "reference-text", txt("Alcance actual: el simulador estima existencias de carbono en cuatro grupos de suelo. La validación y los modelos de recuperación de suelos erosionados forman parte de los objetivos del proyecto y no se presentan como funcionalidades ya implementadas."))))
    ),
    
    # ========================================================
    # PESTANA 2. METODOLOGIA
    # ========================================================
    
    tabPanel(
      
      title = txt("Metodología"), value = "Metodología",
      
      icon = icon("book"),
      
      div(
        
        class = "main-container",
        
        div(
          
          class = "hero-banner",
          
          div(
            class = "hero-title",
            txt("Metodología de estimación")
          ),
          
          div(
            class = "hero-subtitle",
            txt("Fundamentos científicos y modelos predictivos.")
          )
        ),
        
        div(
          
          class = "panel-white",
          
          h3(txt("1. Objetivo de la herramienta")),
          
          p(
            txt("ModSCS² permite estimar las existencias de carbono en plantaciones de Pinus radiata en edad de cosecha, utilizando modelos de regresión publicados y ajustes complementarios para cuatro tipos de suelo representativos de la zona centro-sur de Chile.")
          ),
          
          tags$hr(),
          
          h3(txt("2. Variables de entrada")),
          
          tags$ul(
            
            tags$li(
              txt("Tipo de suelo: arenas, cenizas volcánicas recientes, graníticos y metamórficos.")
            ),
            
            tags$li(
              txt("Volumen forestal en pie con corteza en edad de cosecha, expresado en m³/ha.")
            )
          ),
          
          tags$hr(),
          
          h3(txt("3. Variables de respuesta")),
          
          tags$ul(
            
            tags$li(txt("Carbono total.")),
            
            tags$li(
              txt("Carbono orgánico del suelo (0–100 cm).")
            ),
            
            tags$li(
              txt("Carbono en biomasa total.")
            ),
            
            tags$li(
              txt("Carbono del piso forestal.")
            )
          ),
          
          p(
            txt("Todas las estimaciones se expresan en "),
            tags$b("Mg C/ha.")
          ),
          
          tags$hr(),
          
          h3(txt("4. Ecuaciones predictivas")),
          
          p(
            txt("Las estimaciones se calculan mediante modelos lineales con la siguiente estructura:")
          ),
          
          div(
            
            style = paste0(
              "background:#F0F5F9;",
              "padding:25px;",
              "border-radius:8px;",
              "font-size:25px;",
              "text-align:center;"
            ),
            
            "C = a + b × V"
          ),
          
          tags$br(),
          
          tags$ul(
            
            tags$li(
              txt("C: carbono estimado (Mg C/ha).")
            ),
            
            tags$li(
              txt("a: intercepto del modelo.")
            ),
            
            tags$li(
              txt("b: pendiente del modelo.")
            ),
            
            tags$li(
              txt("V: volumen forestal (m³/ha).")
            )
          ),
          
          tags$hr(),
          
          h3(txt("5. Componente cartográfico")),
          
          p(
            txt("El visor permite explorar la distribución espacial de los cuatro grupos de suelo considerados en la plataforma.")
          ),
          
          p(
            txt("La selección de un polígono actualiza automáticamente el tipo de suelo empleado en las ecuaciones predictivas.")
          ),
          
          p(
            txt("La cartografía utilizada en esta versión es preliminar y deberá validarse antes de su aplicación operacional.")
          ),
          
          p(
            txt("El volumen forestal debe ser ingresado manualmente por el usuario.")
          ),
          
          tags$hr(),
          
          h3(txt("6. Consideraciones y limitaciones")),
          
          tags$ul(
            
            tags$li(
              txt("Los modelos corresponden a plantaciones de Pinus radiata en edad de cosecha.")
            ),
            
            tags$li(
              txt("Los resultados NA indican que no hay una estimación disponible.")
            ),
            
            tags$li(
              txt("Los intervalos de volumen corresponden a medias de los sitios estudiados y no a límites exactos de calibración.")
            ),
            
            tags$li(
              txt("El carbono total se calcula mediante su propia regresión. Los porcentajes se calculan respecto al carbono total estimado; por ello los compartimentos pueden no sumar 100 %.")
            )
          )
        )
      )
    ),
    
    
    # ========================================================
    # PESTANA 3. REFERENCIAS CIENTIFICAS
    # ========================================================
    
    tabPanel(
      
      title = txt("Referencias científicas"), value = "Referencias científicas",
      
      icon = icon("file-lines"),
      
      div(
        
        class = "main-container",
        
        div(
          
          class = "hero-banner",
          
          div(
            class = "hero-title",
            txt("Referencias científicas")
          ),
          
          div(
            class = "hero-subtitle",
            txt("Publicaciones utilizadas para desarrollar ModSCS².")
          )
        ),
        
        div(class = "panel-white reference-card",
            p(class = "apa-reference",
              "Asmussen, M. V., Rubilar, R., Bozo, D., Alzamora, R. M., Elissetche, J. P., Pincheira, M., & Jara, O. (2025). Relationship Between Carbon Stock and Stand Cumulative Production at Harvesting Age of ",
              tags$i("Pinus radiata"),
              " Plantations: A Comparison Between Granitic and Metamorphic Soils. ",
              tags$i("Sustainability"), ", ", tags$i("17"), "(8), 3614. ",
              tags$a(href = "https://doi.org/10.3390/su17083614", target = "_blank", "https://doi.org/10.3390/su17083614")),
            div(class = "reference-text", tags$b(txt("Tipos de suelo: ")), txt("Graníticos y metamórficos."))),
        div(class = "panel-white reference-card",
            p(class = "apa-reference",
              "Bozo, D., Rubilar, R., Campoe, O. C., Alzamora, R. M., Elissetche, J. P., Valverde, J. C., Pizarro, R., Pincheira, M., Valencia, J. C., & Sanhueza, C. (2024). Soil and Site Productivity Effects on Above- and Belowground Radiata Pine Carbon Pools at Harvesting Age. ",
              tags$i("Plants"), ", ", tags$i("13"), "(24), 3482. ",
              tags$a(href = "https://doi.org/10.3390/plants13243482", target = "_blank", "https://doi.org/10.3390/plants13243482")),
            div(class = "reference-text", tags$b(txt("Tipos de suelo: ")), txt("Arenas y cenizas volcánicas recientes.")),
            div(class = "reference-text", txt("Los modelos de biomasa total y piso forestal para arenas y trumaos son ajustes complementarios preliminares facilitados por Daniel Bozo (diciembre de 2026), basados en los datos de Bozo et al. (2024).")))
      )
    )
    ,tabPanel(title = txt("Equipo de trabajo"), value = "Equipo de trabajo", icon = icon("users"),
              div(class = "main-container",
                  div(class = "hero-banner", div(class = "hero-title", txt("Equipo de trabajo")),
                      div(class = "hero-subtitle", txt("Equipo científico y colaboradores del proyecto ModSCS²"))),
                  div(class = "panel-white",
                      div(class = "panel-title", txt("Dirección del proyecto")),
                      div(class = "people-grid leaders",
                          persona("Rafael_Rubilar", "Rafael Rubilar", "Universidad de Concepción", txt("Investigador principal"), "rafaelrubilar@udec.cl"),
                          persona("Oscar_Jara", "Oscar Jara", "Universidad de Concepción", txt("Jefe de proyecto"), "ojara2016@udec.cl"))),
                  div(class = "panel-white", div(class = "panel-title", txt("Investigadores asociados")),
                      div(class = "people-grid",
                          persona("Juan_Elissetche", "Juan P. Elissetche", "UdeC"),
                          persona("Rosa_Alzamora", "Rosa Alzamora", "UdeC"),
                          persona("Roberto_Pizarro", "Roberto Pizarro", "UTAL"),
                          persona("Andres_Fuentes", "Andrés Fuentes", "UFRO"),
                          persona("Rodrigo_Vargas", "Rodrigo Vargas", "UFRO"),
                          persona("Daniel_Bozo", "Daniel Bozo", "UdeC"),
                          persona("Efrain_Duarte", "Efraín Duarte", "UdeC"),
                          persona("Marianne_Asmussen", "Marianne Asmussen", "UdeC"))),
                  div(class = "panel-white", div(class = "panel-title", txt("Investigadores colaboradores")),
                      div(class = "people-grid collaborators",
                          persona("Matias_Pincheira", "Matías Pincheira", "CMPC"),
                          persona("Guillermo_Olmedo", "Guillermo Olmedo", "ARAUCO"),
                          persona("Pia_Silva", "Pía Silva", "CORMA"),
                          persona("Yazna_Rojas", "Yazna Rojas", "INFOR"),
                          persona("Hugo_Rivera", "Hugo Rivera", "CONAF"),
                          persona("Pablo_Ramirez", "Pablo Ramírez", "ARAUCO"))),
                  div(class = "panel-white", div(class = "panel-title", txt("Desarrollo de la plataforma web de simulación de carbono")),
                      div(class = "credits-grid",
                          credito_persona("Efrain_Duarte", "Efraín Duarte", txt("Investigador asociado"), txt("Diseño y desarrollo web"), "efrainduarte@udec.cl"),
                          credito_persona("Rafael_Rubilar", "Rafael Rubilar", txt("Investigador principal"), txt("Revisión y actualización científica"), "rafaelrubilar@udec.cl"),
                          credito_persona("Oscar_Jara", "Oscar Jara", txt("Jefe de proyecto"), txt("Revisión y actualización científica"), "ojara2016@udec.cl")))))
    ,tabPanel(title = txt("Entidades y agradecimientos"), value = "Entidades y agradecimientos", icon = icon("building"),
              div(class = "main-container",
                  div(class = "hero-banner", div(class = "hero-title", txt("Entidades y agradecimientos")),
                      div(class = "hero-subtitle", txt("Colaboración institucional, financiamiento y apoyo al proyecto"))),
                  div(class = "panel-white", div(class = "panel-title", txt("Instituciones principales")),
                      div(class = "logo-grid main-logos",
                          logo_entidad("Logo_CENAMAD", "Centro Nacional para la Industria de la Madera", TRUE),
                          logo_entidad("Logo_UdeC", "Universidad de Concepción", TRUE))),
                  div(class = "panel-white", div(class = "panel-title", txt("Entidades participantes")),
                      div(class = "logo-grid",
                          logo_entidad("Logo_UTAL", "Universidad de Talca"),
                          logo_entidad("Logo_UFRO", "Universidad de La Frontera"),
                          logo_entidad("Logo_CMPC", "CMPC"),
                          logo_entidad("Logo_ARAUCO", "ARAUCO"),
                          logo_entidad("Logo_INFOR", "Instituto Forestal"),
                          logo_entidad("Logo_CONAF", "Corporación Nacional Forestal"),
                          logo_entidad("Logo_CORMA", "CORMA"))),
                  div(class = "panel-white", div(class = "panel-title", txt("Financiamiento y reconocimientos")),
                      div(class = "logo-grid",
                          logo_entidad("Logo_ANID", "Agencia Nacional de Investigación y Desarrollo"),
                          div(class = "logo-tile", tags$b("ANID Basal"), p("FB210015"), tags$b(txt("ANID Doctorado")), p("2024-21240118")),
                          logo_entidad("Logo_Forestales_UdeC", "Facultad de Ciencias Forestales, UdeC"),
                          logo_entidad("Logo_LISAB", "Laboratorio de Investigación en Suelos, Aguas y Bosques")),
                      div(class = "minor-title", "Cooperativa de Productividad Forestal"),
                      tags$img(class = "cpf-image", src = "instituciones/Logo_CPF.jpg", alt = "Cooperativa de Productividad Forestal y universidades integrantes"))))
    
  ),
  banderas_modscs,
  div(class = "footer-app", "ModSCS² | CENAMAD · Universidad de Concepción", tags$br(), txt("Versión 1.0 · 2026"))
)


# ============================================================
# 12. SERVIDOR
# ============================================================

formato_numero_base <- formato_numero
formato_ecuacion_base <- formato_ecuacion
server <- function(input, output, session) {
  idioma <- reactive({
    x <- input$idioma_modscs
    if (is.null(x) || !x %in% c("es", "en", "pt")) "es" else x
  })
  tr <- function(x) traducir(x, idioma())
  formato_numero <- function(x, decimales = 2) formato_numero_base(x, decimales, idioma())
  formato_ecuacion <- function(a, b) formato_ecuacion_base(a, b, idioma())
  observeEvent(idioma(), {
    sel <- isolate(input$tipo_suelo)
    if (is.null(sel)) sel <- "Graniticos"
    updateSelectInput(session, "tipo_suelo", label = tr("Tipo de suelo"),
                      choices = setNames(unname(tipos_suelo), tr(names(tipos_suelo))), selected = sel)
    updateNumericInput(session, "volumen", label = tr("Volumen forestal (m³/ha)"))
    updateSliderInput(session, "volumen_slider", label = tr("Ajustar volumen"))
    updateActionButton(session, "restablecer", label = tr("Restablecer parámetros"), icon = icon("rotate-left"))
  }, ignoreInit = TRUE)
  
  
  # ----------------------------------------------------------
  # 12.1 SINCRONIZAR VOLUMEN Y SLIDER
  # ----------------------------------------------------------
  
  observeEvent(
    
    input$volumen_slider,
    
    {
      
      if (
        !isTRUE(
          all.equal(
            input$volumen,
            input$volumen_slider
          )
        )
      ) {
        
        updateNumericInput(
          
          session,
          
          "volumen",
          
          value = input$volumen_slider
        )
      }
    },
    
    ignoreInit = TRUE
  )
  
  
  observeEvent(
    
    input$volumen,
    
    {
      
      v <- input$volumen
      
      if (
        length(v) == 1 &&
        !is.na(v) &&
        is.finite(v) &&
        v >= 200 &&
        v <= 800
      ) {
        
        if (
          !isTRUE(
            all.equal(
              input$volumen_slider,
              v
            )
          )
        ) {
          
          updateSliderInput(
            
            session,
            
            "volumen_slider",
            
            value = v
          )
        }
      }
    },
    
    ignoreInit = TRUE
  )
  
  
  # ----------------------------------------------------------
  # 12.2 RESTABLECER PARAMETROS
  # ----------------------------------------------------------
  
  observeEvent(input$restablecer, {
    
    updateSelectInput(
      
      session,
      
      "tipo_suelo",
      
      selected = "Graniticos"
    )
    
    updateNumericInput(
      
      session,
      
      "volumen",
      
      value = 500
    )
    
    updateSliderInput(
      
      session,
      
      "volumen_slider",
      
      value = 500
    )
    
    session$sendCustomMessage(
      
      "modscs_reset_map",
      
      list(
        reset = TRUE
      )
    )
  })
  
  
  # ----------------------------------------------------------
  # 12.3 GENERAR MAPA INTERACTIVO
  # ----------------------------------------------------------
  
  output$mapa_suelos <- renderLeaflet({
    
    shiny::validate(
      
      shiny::need(
        
        is.null(
          mapa_preparado$error
        ),
        
        if (
          !is.null(mapa_preparado$error)
        ) {
          mapa_preparado$error
        } else {
          traducir("No hay información cartográfica disponible.", isolate(idioma()))
        }
      )
    )
    
    
    # Mapa base
    
    mapa <- leaflet(
      
      options = leafletOptions(
        
        zoomControl = TRUE,
        
        minZoom = 4,
        
        maxZoom = 18,
        
        preferCanvas = TRUE
      )
      
    ) %>%
      
      addProviderTiles(
        
        providers$Esri.WorldImagery,
        
        group = "Imagen satelital"
      ) %>%
      
      addProviderTiles(
        
        providers$OpenStreetMap,
        
        group = "Mapa de calles"
      ) %>%
      
      addLayersControl(
        
        baseGroups = c(
          
          "Imagen satelital",
          
          "Mapa de calles"
        ),
        
        options = layersControlOptions(
          
          collapsed = FALSE
        ),
        
        position = "topright"
      ) %>%
      
      hideGroup(
        
        "Mapa de calles"
      ) %>%
      
      addScaleBar(
        
        position = "bottomleft",
        
        options = scaleBarOptions(
          
          metric = TRUE,
          
          imperial = FALSE
        )
      ) %>%
      
      setView(
        
        lng = -72.5,
        
        lat = -37.2,
        
        zoom = 7
      )
    
    
    # Transferir GeoJSON directamente al navegador.
    #
    # Leaflet JavaScript dibuja los poligonos, evitando
    # operaciones espaciales adicionales durante la simulacion.
    
    htmlwidgets::onRender(
      
      mapa,
      
      "
      function(el, x, data) {

        var map = this;
        if (typeof ResizeObserver !== 'undefined') {
          var resizeObserver = new ResizeObserver(function() {
            map.invalidateSize({pan: false, debounceMoveend: true});
          });
          resizeObserver.observe(el);
        }

        var selectedLayer = null;
        function mapText(es) { return window.modscsTranslate ? window.modscsTranslate(es) : es; }
        function legendHTML() {
          return '<strong>' + mapText('Tipos de suelo') + '</strong><br>' +
            ['Arenas','Trumaos','Graníticos','Metamórficos'].map(function(n,i) {
              return '<i style=background:' + ['#D9D9D9','#42A56A','#D97706','#956CC1'][i] + '></i>' + mapText(n);
            }).join('<br>');
        }

function polygonStyle(feature) {

  return {

    fillColor: feature.properties.color_suelo,
    stroke: false,
    color: null,
    weight: 0,
    opacity: 0,
    fillOpacity: 0.72
  };
}


        var soilLayer = L.geoJSON(

          data.geojson,

          {

            style: polygonStyle,

            onEachFeature: function(feature, layer) {

              var props = feature.properties;

              layer.bindTooltip(

                mapText(props.nombre_suelo),

                {

                  sticky: true,

                  direction: 'auto'
                }
              );


              layer.on({

mouseover: function(e) {

  if (selectedLayer !== layer) {

    layer.setStyle({
      fillOpacity: 0.90
    });
  }
},

mouseout: function(e) {

  if (selectedLayer !== layer) {

    soilLayer.resetStyle(layer);
  }
},

click: function(e) {

  if (selectedLayer !== null) {

    soilLayer.resetStyle(selectedLayer);
  }

  selectedLayer = layer;

  layer.setStyle({
    fillOpacity: 0.95
  });

  if (layer.bringToFront) {
    layer.bringToFront();
  }

  var popupContent =
    '<strong>' + mapText('Suelo seleccionado') + '</strong>' +
    '<br>' +
    mapText(props.nombre_suelo);

  layer.bindPopup(
    popupContent
  ).openPopup();

  Shiny.setInputValue(
    'mapa_tipo_suelo',
    props.tipo_suelo,
    {priority: 'event'}
  );
}
              });
            }
          }

        ).addTo(map);


        // Ajustar mapa a la extension real del GeoJSON.

        if (soilLayer.getBounds().isValid()) {

          map.fitBounds(

            soilLayer.getBounds(),

            {

              padding: [15, 15]
            }
          );
        }


        // Leyenda cartografica.

        var legend = L.control({

          position: 'bottomright'
        });

        legend.onAdd = function(map) {

          var div = L.DomUtil.create(

            'div',

            'map-legend'
          );

          div.innerHTML = legendHTML();
          return div;
        };

        legend.addTo(map);
        function refreshMapLanguage() {
          soilLayer.eachLayer(function(layer) {
            var n = mapText(layer.feature.properties.nombre_suelo);
            layer.setTooltipContent(n);
            if (layer.getPopup()) layer.setPopupContent('<strong>' + mapText('Suelo seleccionado') + '</strong><br>' + n);
          });
          if (legend.getContainer()) legend.getContainer().innerHTML = legendHTML();
          el.querySelectorAll('.leaflet-control-layers-base label span').forEach(function(n) {
            if (n.children.length) return;
            if (!n.dataset.modscsOriginal) n.dataset.modscsOriginal = n.textContent.trim();
            n.textContent = ' ' + mapText(n.dataset.modscsOriginal);
          });
        }
        document.addEventListener('modscs-language', refreshMapLanguage);
        refreshMapLanguage();


        // Limpiar resaltado al cambiar manualmente el suelo.

        Shiny.addCustomMessageHandler(

          'modscs_sync_soil',

          function(message) {

            if (

              selectedLayer !== null &&

              selectedLayer.feature.properties.tipo_suelo !==

              message.suelo

            ) {

              soilLayer.resetStyle(

                selectedLayer
              );

              selectedLayer = null;

              map.closePopup();
            }
          }
        );


        // Restablecer la vista cartografica.

        Shiny.addCustomMessageHandler(

          'modscs_reset_map',

          function(message) {

            if (selectedLayer !== null) {

              soilLayer.resetStyle(

                selectedLayer
              );

              selectedLayer = null;
            }

            map.closePopup();

            if (soilLayer.getBounds().isValid()) {

              map.fitBounds(

                soilLayer.getBounds(),

                {padding: [15, 15]}
              );
            }
          }
        );
      }
      ",

data = list(
  
  geojson = mapa_preparado$geojson
)
    )
  })
  
  
  # ----------------------------------------------------------
  # 12.4 SELECCION AUTOMATICA DE SUELO DESDE EL MAPA
  # ----------------------------------------------------------
  
  observeEvent(input$mapa_tipo_suelo, {
    
    suelo <- input$mapa_tipo_suelo
    
    if (suelo %in% modelos$Suelo) {
      
      updateSelectInput(
        
        session,
        
        inputId = "tipo_suelo",
        
        selected = suelo
      )
    }
  })
  
  
  # Sincronizar seleccion manual con el mapa.
  
  observeEvent(input$tipo_suelo, {
    
    session$sendCustomMessage(
      
      "modscs_sync_soil",
      
      list(
        
        suelo = input$tipo_suelo
      )
    )
  })
  
  
  # Mostrar el suelo activo.
  
  output$suelo_seleccionado <- renderUI({
    
    req(input$tipo_suelo)
    
    suelo <- input$tipo_suelo
    
    div(
      
      class = "map-selection",
      
      span(
        
        class = "soil-color-dot",
        
        style = paste0(
          
          "background:",
          
          colores_suelos[suelo],
          
          ";"
        )
      ),
      
      tags$b(tr("Suelo activo:")),
      
      unname(
        tr(etiquetas_suelos[suelo])
      )
    )
  })
  
  
  # ----------------------------------------------------------
  # 12.5 SELECCIONAR MODELO
  # ----------------------------------------------------------
  
  modelo_actual <- reactive({
    
    req(input$tipo_suelo)
    
    modelos[
      
      modelos$Suelo == input$tipo_suelo,
      
      ,
      
      drop = FALSE
    ]
  })
  
  
  # ----------------------------------------------------------
  # 12.6 VALIDAR VOLUMEN
  # ----------------------------------------------------------
  
  volumen_valido <- reactive({
    
    v <- input$volumen
    
    shiny::validate(
      
      shiny::need(
        
        length(v) == 1 &&
          !is.na(v) &&
          is.finite(v) &&
          v > 0,
        
        tr("Ingrese un volumen forestal válido mayor que cero.")
      )
    )
    
    v
  })
  
  
  # ----------------------------------------------------------
  # 12.7 CALCULAR CARBONO
  # ----------------------------------------------------------
  
  resultados <- reactive({
    
    m <- modelo_actual()
    
    v <- volumen_valido()
    
    data.frame(
      
      Compartimento = c(
        
        tr("Carbono total"),
        
        tr("Carbono orgánico del suelo"),
        
        tr("Carbono en biomasa total"),
        
        tr("Carbono del piso forestal")
      ),
      
      Carbono = c(
        
        calcular_carbono(
          m$CT_a,
          m$CT_b,
          v
        ),
        
        calcular_carbono(
          m$CS_a,
          m$CS_b,
          v
        ),
        
        calcular_carbono(
          m$CB_a,
          m$CB_b,
          v
        ),
        
        calcular_carbono(
          m$CP_a,
          m$CP_b,
          v
        )
      ),
      
      R2 = c(
        
        m$CT_R2,
        
        m$CS_R2,
        
        m$CB_R2,
        
        m$CP_R2
      ),
      
      Color = c(
        
        color_total,
        
        color_suelo,
        
        color_verde,
        
        color_piso
      ),
      
      stringsAsFactors = FALSE
    )
  })
  
  
  # ----------------------------------------------------------
  # 12.8 TARJETAS DINAMICAS
  # ----------------------------------------------------------
  
  output$card_total <- renderUI({
    
    r <- resultados()
    
    tarjeta_carbono(
      idioma = idioma(),
      
      titulo = tr("Carbono total estimado"),
      
      valor = r$Carbono[1],
      porcentaje = if (is.finite(r$Carbono[1]) && r$Carbono[1] > 0 &&
                       is.finite(r$Carbono[1]) && r$Carbono[1] >= 0) 100 * r$Carbono[1] / r$Carbono[1] else NA_real_,
      
      color = color_total,
      
      icono = "bar-chart-fill",
      
      r2 = r$R2[1],
      
      total = TRUE
    )
  })
  
  
  output$card_suelo <- renderUI({
    
    r <- resultados()
    
    tarjeta_carbono(
      idioma = idioma(),
      
      titulo = tr("Carbono orgánico del suelo (0–100 cm)"),
      
      valor = r$Carbono[2],
      porcentaje = if (is.finite(r$Carbono[1]) && r$Carbono[1] > 0 &&
                       is.finite(r$Carbono[2]) && r$Carbono[2] >= 0) 100 * r$Carbono[2] / r$Carbono[1] else NA_real_,
      
      color = color_suelo,
      
      icono = "layers-fill",
      
      r2 = r$R2[2]
    )
  })
  
  
  output$card_biomasa <- renderUI({
    
    r <- resultados()
    
    tarjeta_carbono(
      idioma = idioma(),
      
      titulo = tr("Carbono en biomasa total"),
      
      valor = r$Carbono[3],
      porcentaje = if (is.finite(r$Carbono[1]) && r$Carbono[1] > 0 &&
                       is.finite(r$Carbono[3]) && r$Carbono[3] >= 0) 100 * r$Carbono[3] / r$Carbono[1] else NA_real_,
      
      color = color_verde,
      
      icono = "tree-fill",
      
      r2 = r$R2[3]
    )
  })
  
  
  output$card_piso <- renderUI({
    
    r <- resultados()
    
    tarjeta_carbono(
      idioma = idioma(),
      
      titulo = tr("Carbono del piso forestal"),
      
      valor = r$Carbono[4],
      porcentaje = if (is.finite(r$Carbono[1]) && r$Carbono[1] > 0 &&
                       is.finite(r$Carbono[4]) && r$Carbono[4] >= 0) 100 * r$Carbono[4] / r$Carbono[1] else NA_real_,
      
      color = color_piso,
      
      icono = "flower1",
      
      r2 = r$R2[4]
    )
  })
  
  
  # ----------------------------------------------------------
  # 12.9 INTERVALO DE VOLUMEN
  # ----------------------------------------------------------
  
  output$rango_volumen <- renderUI({
    
    m <- modelo_actual()
    
    div(
      
      class = "info-box",
      
      tags$b(
        tr("Intervalo de referencia")
      ),
      
      tags$br(),
      
      paste0(
        
        formato_numero(
          m$V_min,
          1
        ),
        
        " – ",
        
        formato_numero(
          m$V_max,
          1
        ),
        
        " m³/ha"
      ),
      
      tags$br(),
      
      tr("Medias de los sitios estudiados.")
    )
  })
  
  
  # ----------------------------------------------------------
  # 12.10 ADVERTENCIAS
  # ----------------------------------------------------------
  
  output$advertencias <- renderUI({
    
    m <- modelo_actual()
    
    v <- volumen_valido()
    
    mensajes <- list()
    
    
    if (
      v < m$V_min ||
      v > m$V_max
    ) {
      
      mensajes[[length(mensajes) + 1]] <- div(
        
        class = "warning-box",
        
        bs_icon(
          "exclamation-triangle-fill"
        ),
        
        tags$b(tr(" Advertencia: ")),
        
        tr("El volumen ingresado se encuentra fuera del intervalo de medias de los sitios estudiados. Interprete los resultados con precaución.")
      )
      
    } else {
      
      mensajes[[length(mensajes) + 1]] <- div(
        
        class = "success-box",
        
        bs_icon(
          "check-circle-fill"
        ),
        
        tr(" El volumen ingresado está dentro del intervalo de medias de los sitios estudiados.")
      )
    }
    
    
    do.call(
      tagList,
      mensajes
    )
  })
  
  
  # ----------------------------------------------------------
  # 12.11 REFERENCIA CIENTIFICA
  # ----------------------------------------------------------
  
  # ----------------------------------------------------------
  # 12.12 GRAFICO DE CARBONO POR COMPARTIMENTO
  # ----------------------------------------------------------
  
  output$grafico_carbono <- renderPlotly({
    
    df <- resultados()
    
    df$Etiqueta <- c(
      
      tr("Carbono total"),
      
      tr("Suelo"),
      
      tr("Biomasa"),
      
      tr("Piso forestal")
    )
    
    df <- df[
      !is.na(df$Carbono),
      ,
      drop = FALSE
    ]
    
    df$Tooltip <- paste0(
      
      df$Compartimento,
      
      tr("<br>Carbono: "),
      
      vapply(
        
        df$Carbono,
        
        formato_numero,
        
        character(1)
      ),
      
      " Mg C/ha"
    )
    
    
    plot_ly(
      
      data = df,
      
      x = ~Carbono,
      
      y = ~Etiqueta,
      
      type = "bar",
      
      orientation = "h",
      
      marker = list(
        
        color = df$Color
      ),
      
      text = vapply(
        
        df$Carbono,
        
        formato_numero,
        
        character(1)
      ),
      
      textposition = "auto",
      
      hovertext = ~Tooltip,
      
      hoverinfo = "text"
      
    ) %>%
      
      layout(
        
        xaxis = list(
          
          title = tr("Carbono (Mg C/ha)"),
          
          zeroline = TRUE,
          
          gridcolor = "#EDF0F3"
        ),
        
        yaxis = list(
          
          title = "",
          
          categoryorder = "array",
          
          categoryarray = rev(
            c(
              tr("Carbono total"),
              tr("Suelo"),
              tr("Biomasa"),
              tr("Piso forestal")
            )
          )
        ),
        
        margin = list(
          
          l = 92,
          
          r = 20,
          
          t = 10,
          
          b = 42
        ),
        
        paper_bgcolor = "white",
        
        plot_bgcolor = "white",
        
        font = list(
          
          family = "Arial",
          
          size = 12,
          
          color = "#34495E"
        ),
        
        separators = if (idioma() == "en") ".," else ",.",
        
        showlegend = FALSE
        
      ) %>%
      
      config(
        
        displaylogo = FALSE,
        
        responsive = TRUE,
        
        locale = if (idioma() == "en") "en-US" else if (idioma() == "pt") "pt-BR" else "es",
        
        modeBarButtonsToRemove = c(
          
          "select2d",
          
          "lasso2d"
        )
      )
  })
  
  
  # ----------------------------------------------------------
  # 12.13 GRAFICO VOLUMEN VS CARBONO
  # ----------------------------------------------------------
  
  output$grafico_modelo <- renderPlotly({
    
    m <- modelo_actual()
    
    v <- volumen_valido()
    
    volumen_referencia <- seq(
      
      m$V_min,
      
      m$V_max,
      
      length.out = 100
    )
    
    df_modelo <- data.frame(
      
      Volumen = volumen_referencia,
      
      Carbono = m$CT_a +
        
        m$CT_b * volumen_referencia
    )
    
    carbono_actual <- calcular_carbono(
      
      m$CT_a,
      
      m$CT_b,
      
      v
    )
    
    
    p <- plot_ly() %>%
      
      add_lines(
        
        data = df_modelo,
        
        x = ~Volumen,
        
        y = ~Carbono,
        
        name = tr("Modelo predictivo"),
        
        line = list(
          
          color = color_verde,
          
          width = 3
        ),
        
        hovertemplate = paste0(
          
          tr("Volumen: %{x:.1f} m³/ha"),
          
          tr("<br>Carbono: %{y:.2f} Mg C/ha"),
          
          "<extra></extra>"
        )
      )
    
    
    if (
      v < m$V_min ||
      v > m$V_max
    ) {
      
      extremo <- if (
        v < m$V_min
      ) {
        
        m$V_min
        
      } else {
        
        m$V_max
      }
      
      
      p <- p %>%
        
        add_lines(
          
          x = c(
            extremo,
            v
          ),
          
          y = c(
            
            m$CT_a +
              m$CT_b * extremo,
            
            carbono_actual
          ),
          
          name = tr("Fuera del intervalo"),
          
          line = list(
            
            color = "#D69A2D",
            
            width = 2,
            
            dash = "dash"
          )
        )
    }
    
    
    p %>%
      
      add_markers(
        
        x = v,
        
        y = carbono_actual,
        
        name = tr("Simulación actual"),
        
        marker = list(
          
          color = color_azul,
          
          size = 12,
          
          line = list(
            
            color = "white",
            
            width = 2
          )
        ),
        
        hovertemplate = paste0(
          
          tr("Simulación actual"),
          
          tr("<br>Volumen: %{x:.1f} m³/ha"),
          
          tr("<br>Carbono: %{y:.2f} Mg C/ha"),
          
          "<extra></extra>"
        )
        
      ) %>%
      
      layout(
        
        xaxis = list(
          
          title = list(text = tr("Volumen forestal (m³/ha)"), standoff = 12),
          automargin = TRUE,
          
          range = c(
            
            min(m$V_min, v) - 20,
            
            max(m$V_max, v) + 20
          ),
          
          gridcolor = "#EDF0F3"
        ),
        
        yaxis = list(
          
          title = tr("Carbono total (Mg C/ha)"),
          
          gridcolor = "#EDF0F3"
        ),
        
        legend = list(
          
          orientation = "h",
          
          x = 0,
          
          y = 1.08,
          yanchor = "bottom",
          xanchor = "left",
          font = list(size = 10)
        ),
        
        margin = list(
          
          l = 65,
          
          r = 20,
          
          t = 72,
          
          b = 58
        ),
        
        paper_bgcolor = "white",
        
        plot_bgcolor = "white",
        
        font = list(
          
          family = "Arial",
          
          size = 12,
          
          color = "#34495E"
        ),
        
        separators = if (idioma() == "en") ".," else ",."
        
      ) %>%
      
      config(
        
        displaylogo = FALSE,
        
        responsive = TRUE,
        
        locale = if (idioma() == "en") "en-US" else if (idioma() == "pt") "pt-BR" else "es"
      )
  })
  
  
  # ----------------------------------------------------------
  # 12.14 TABLA DE ECUACIONES
  # ----------------------------------------------------------
  
  output$tabla_ecuaciones <- renderDT({
    
    m <- modelo_actual()
    
    r <- resultados()
    
    tabla <- data.frame(
      
      Compartimento = r$Compartimento,
      
      Ecuacion = c(
        
        formato_ecuacion(
          m$CT_a,
          m$CT_b
        ),
        
        formato_ecuacion(
          m$CS_a,
          m$CS_b
        ),
        
        formato_ecuacion(
          m$CB_a,
          m$CB_b
        ),
        
        formato_ecuacion(
          m$CP_a,
          m$CP_b
        )
      ),
      
      R2 = vapply(
        
        r$R2,
        
        formato_numero,
        
        character(1),
        
        decimales = 3
      ),
      
      Resultado = vapply(
        
        r$Carbono,
        
        formato_numero,
        
        character(1)
      ),
      
      Unidad = ifelse(
        
        is.na(r$Carbono),
        
        "—",
        
        "Mg C/ha"
      ),
      
      Fuente = rep(m$Referencia, nrow(r)),
      
      stringsAsFactors = FALSE
    )
    
    
    names(tabla) <- c(
      
      tr("Compartimento"),
      
      tr("Ecuación predictiva"),
      
      "R²",
      
      tr("Carbono estimado"),
      
      tr("Unidad"),
      
      tr("Fuente")
    )
    
    
    datatable(
      
      tabla,
      
      rownames = FALSE,
      
      selection = "none",
      
      class = "compact stripe hover",
      
      width = "100%",
      
      options = list(
        
        dom = "t",
        
        paging = FALSE,
        
        ordering = FALSE,
        
        searching = FALSE,
        
        scrollX = TRUE,
        
        autoWidth = FALSE,
        
        columnDefs = list(
          list(className = "dt-center", targets = c(2, 3))
        ),
        
        language = list(
          
          emptyTable = tr("No hay resultados disponibles")
        )
      )
      
    ) %>%
      
      formatStyle(
        
        columns = names(tabla),
        
        fontSize = "12px",
        
        color = "#34495E"
        
      ) %>%
      
      formatStyle(
        
        c("R²", tr("Carbono estimado")),
        textAlign = "center"
      ) %>%
      
      formatStyle(
        tr("Carbono estimado"),
        
        fontWeight = "bold",
        
        color = color_azul
      )
  })
}


# ============================================================
# 13. EJECUTAR APLICACION
# ============================================================

shinyApp(
  
  ui = ui,
  
  server = server
)
