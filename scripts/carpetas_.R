# Instalar {here} si todavía no lo tenés
if (!require("here")) install.packages("here")
Dlibrary(here)

# 1. Activar el paquete {here}
library(here)

# 2. Crear la carpetas 
dir.create(here("datos", "primarios"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("datos", "procesados"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("scripts"), showWarnings = FALSE)
dir.create(here("docs"), showWarnings = FALSE)

# 3. Configurar .gitignore para excluir datos primarios y credenciales
reglas_gitignore <- c(
  ".Rproj.user",
  ".Rhistory",
  ".RData",
  ".Ruserdata",
  ".Renviron",
  "datos/primarios/"
)

writeLines(reglas_gitignore, here(".gitignore"))
