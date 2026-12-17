# ============================================================
# PUBLICACION WEB DE MODSCS
# ============================================================

# Directorio principal del proyecto
# Cambiar esta ruta si se ejecuta en otra computadora.

setwd(
  "D:/Efrain_Duarte/Dropbox/Anillo_UdeC/Proyectos/CENAMAD/Interfaz/MODSCS_v1"
)

# Paquetes necesarios para la publicacion y sus dependencias

paquetes_web <- c(
  "shinylive",
  "httpuv",
  "carrier",
  "mirai"
)

# Instalar solamente los paquetes faltantes

faltantes_web <- paquetes_web[
  !paquetes_web %in% rownames(installed.packages())
]

if (length(faltantes_web) > 0) {
  
  install.packages(
    faltantes_web,
    repos = "https://cloud.r-project.org"
  )
  
}

# Verificar que los paquetes requeridos quedaron instalados

stopifnot(all(paquetes_web %in% rownames(installed.packages())))

# Verificar existencia de la aplicacion

stopifnot(file.exists("App/app.R"))

# Exportar aplicacion a Shinylive
# Reutilizar los paquetes WebAssembly guardados en cache.

shinylive::export(
  appdir = "App",
  destdir = "docs",
  package_cache = TRUE
)

# Configuracion para GitHub Pages

if (!file.exists("docs/.nojekyll")) {
  stopifnot(file.create("docs/.nojekyll"))
}

# Confirmar exportacion

stopifnot(file.exists("docs/index.html"))

cat("\nExportacion completada correctamente.\n")

# Probar aplicacion web localmente
# Presionar Esc para detener el servidor despues de la prueba.

httpuv::runStaticServer(
  "docs",
  port = 8008
)