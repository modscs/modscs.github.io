# ============================================================
# PUBLICACION WEB DE MODSCS
# ============================================================

# Directorio principal del proyecto

setwd(
  "D:/Efrain_Duarte/Dropbox/Anillo_UdeC/Proyectos/CENAMAD/Interfaz/MODSCS_v1"
)

# Paquetes necesarios para la publicacion

paquetes_web <- c(
  "shinylive",
  "httpuv"
)

# Instalar paquetes faltantes

faltantes_web <- paquetes_web[
  !paquetes_web %in% rownames(installed.packages())
]

if (length(faltantes_web) > 0) {
  
  install.packages(
    faltantes_web,
    repos = "https://cloud.r-project.org"
  )
  
}

# Verificar existencia de la aplicacion

stopifnot(file.exists("App/app.R"))

# Exportar aplicacion a Shinylive

shinylive::export(
  appdir = "App",
  destdir = "docs"
)

# Configuracion para GitHub Pages

file.create("docs/.nojekyll")

# Confirmar exportacion

stopifnot(file.exists("docs/index.html"))

cat("\nExportacion completada correctamente.\n")

# Probar aplicacion web localmente

httpuv::runStaticServer(
  "docs",
  port = 8008
)