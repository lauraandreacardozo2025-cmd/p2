# ==============================================================================
# SCRIPT 01: Descarga correguido y Filtrado de mortalidad por codigo cie-10 N17-N18-N19
# ==============================================================================

# ==============================================================================
# 1. ACTIVAR LOS PAQUETES DE TRABAJO
# ==============================================================================
# Al correr estas líneas vas a habilitar las funciones de data.table, tidyverse y here.
library(data.table)
library(tidyverse)
library(here)

# ==============================================================================
# 2. ARCHIVOS CSV A UTILIZAR
# ==============================================================================
# Al correr esta línea voy a guardar los nombres exactos de los 5 años elegidos.
archivos <- c(
  "defweb17.csv",
  "defweb18.csv",
  "defweb19.csv",
  "defweb22_0.csv",
  "defweb23.csv"
)

# ==============================================================================
# 3. Direccion WEB del REPOSITORIO EN GITHUB
# ==============================================================================
# Al correr estas líneas voy a construir el enlace directo hacia tu carpeta en GitHub.
dominio <- paste0("https://", "raw", ".githubusercontent", ".com/")
usuario <- "lauraandreacardozo2025-cmd"
repo    <- "deis_del_17al23"
rama    <- "main"
carpeta <- "deis"

base_url <- paste0(dominio, usuario, "/", repo, "/", rama, "/", carpeta, "/")

# ==============================================================================
# 4. Descarga de los archivos en la carpeta "datos/primarios/"
# ==============================================================================
# Al correr este bucle voy a bajar cada CSV a "datos/primarios/" si aún no existe allí.
for (nombre in archivos) {
  
  ruta_destino <- here("datos", "primarios", nombre)
  
  if (!file.exists(ruta_destino)) {
    download.file(
      url = paste0(base_url, nombre),
      destfile = ruta_destino
    )
  }
}

# ==============================================================================
# 5. Funión para leer y unir las 5 bases 
# ==============================================================================
# Al correr este bloque voy a crear y ejecutar la función "cargar_deis_dt()" 
# para leer los 5 archivos y abrirlos en una sola tabla maestra ("deis").
cargar_deis_dt <- function(lista_archivos) {
  
  rutas_completas <- here("datos", "primarios", lista_archivos)
  
  tablas <- lapply(
    X = rutas_completas,
    FUN = fread,
    encoding = "UTF-8",
    na.strings = c("", "sin dato")
  )
  names(tablas) <- lista_archivos
  
  resultado <- rbindlist(
    l = tablas,
    use.names = TRUE,
    fill = TRUE,
    idcol = "archivo_origen"
  )
  
  return(resultado)
}

deis <- cargar_deis_dt(archivos)

# ==============================================================================
# 6. CONVERTIR LA TABLA MAESTRA A FORMATO DATA.TABLE
# ==============================================================================
# Al correr esta línea vas a habilitar la edición rápida por referencia en "deis".
setDT(deis)

# ==============================================================================
# 7. EXTRAER EL AÑO NUMÉRICO DESDE EL NOMBRE DE CADA ARCHIVO
# ==============================================================================
# Al correr esta línea vas a crear la columna "anio" como número entero (2017 a 2023).
deis[, anio := as.integer(paste0("20", sub(".*?(\\d{2}).*", "\\1", archivo_origen)))]

# ==============================================================================
# 8. ESTANDARIZAR EL CÓDIGO DE JURISDICCIÓN ("PROVRES") A TEXTO DE 2 DÍGITOS
# ==============================================================================
# Al correr esta línea vas a recuperar los ceros iniciales ("02" CABA, "06" BsAs).
deis[, PROVRES := sprintf("%02d", PROVRES)]

# ==============================================================================
# 9. ESTANDARIZAR "SEXO", "CAUSA" Y "CUENTA"
# ==============================================================================
# Al correr estas líneas vas a dejar SEXO como texto, CAUSA en mayúsculas sin 
# espacios y CUENTA como número para poder sumar defunciones.
deis[, SEXO   := as.character(SEXO)]
deis[, CAUSA  := toupper(trimws(CAUSA))]
deis[, CUENTA := as.numeric(CUENTA)]

# ==============================================================================
# 10. CORREGIR LA CODIFICACIÓN DE CARACTERES EN "GRUPEDAD"
# ==============================================================================
# Al correr esta línea vas a pasar GRUPEDAD de Latin-1 a UTF-8 para arreglar tildes.
deis[, GRUPEDAD := trimws(iconv(GRUPEDAD, from = "latin1", to = "UTF-8"))]



############ ==============================================================================
# 11. FILTRAR DEFUNCIONES POR INSUFICIENCIA RENAL (CIE-10: N17, N18, N19)########
# ==============================================================================
# Al correr esta línea vas a crear "deis_renal" únicamente con las muertes por 
# insuficiencia renal aguda (N17), crónica (N18) y no especificada (N19).
deis_renal <- deis[grepl("^(N17|N18|N19)", CAUSA)]

# ==============================================================================
# 12. CREAR COLUMNA CON EL NOMBRE DE CADA JURISDICCIÓN ("jurisdiccion")
# ==============================================================================
# Al correr este bloque vas a agregar el nombre oficial de cada provincia sin 
# borrar el código original "PROVRES".
dicc_provincias <- c(
  "02" = "CABA", "06" = "Buenos Aires", "10" = "Catamarca", "14" = "Córdoba",
  "18" = "Corrientes", "22" = "Chaco", "26" = "Chubut", "30" = "Entre Ríos",
  "34" = "Formosa", "38" = "Jujuy", "42" = "La Pampa", "46" = "La Rioja",
  "50" = "Mendoza", "54" = "Misiones", "58" = "Neuquén", "62" = "Río Negro",
  "66" = "Salta", "70" = "San Juan", "74" = "San Luis", "78" = "Santa Cruz",
  "82" = "Santa Fe", "86" = "Santiago del Estero", "90" = "Tucumán",
  "94" = "Tierra del Fuego", "98" = "Otro país", "99" = "Sin especificar"
)

deis_renal[, jurisdiccion := fcoalesce(dicc_provincias[PROVRES], "Sin especificar")]

# ==============================================================================
# 13. CREAR COLUMNA CON LA ETIQUETA DE SEXO ("sexo_etiqueta")
# ==============================================================================
# Al correr este bloque vas a traducir los códigos 1, 2 y 9 a texto legible.
deis_renal[, sexo_etiqueta := fcase(
  SEXO == "1", "Varón",
  SEXO == "2", "Mujer",
  default = "Indeterminado / Sin dato"
)]

# ==============================================================================
# 14. CREAR COLUMNA CON LA DESCRIPCIÓN DE LA CAUSA CIE-10 ("causa_etiqueta")
# ==============================================================================
# Al correr este bloque vas a etiquetar N17, N18 y N19 con su nombre clínico.
deis_renal[, causa_etiqueta := fcase(
  CAUSA == "N17", "N17 - Insuficiencia renal aguda",
  CAUSA == "N18", "N18 - Enfermedad renal crónica",
  CAUSA == "N19", "N19 - Insuficiencia renal no especificada"
)]

# ==============================================================================
# 15. SANEAR DUPLICADOS DE CODIFICACIÓN EN "GRUPEDAD" DE "deis_renal"
# ==============================================================================
# Al correr este bloque vas a unificar "Menor de 1 año" y "80 y más" en 18 categorías.
deis_renal[, GRUPEDAD := fcase(
  grepl("^01_", GRUPEDAD), "01_Menor de 1 año",
  grepl("^17_", GRUPEDAD), "17_80 y más",
  default = GRUPEDAD
)]

# ==============================================================================
# 16. CREAR COLUMNA DE EDAD LIMPIA Y ORDENADA COMO FACTOR ("edad_etiqueta")
# ==============================================================================
# Al correr este bloque vas a quitar los prefijos numéricos ("01_") y ordenar 
# cronológicamente las edades de menor a mayor para tus tablas y gráficos.
niveles_edad <- c(
  "Menor de 1 año", "1 a 9", "10 a 14", "15 a 19", "20 a 24", "25 a 29",
  "30 a 34", "35 a 39", "40 a 44", "45 a 49", "50 a 54", "55 a 59",
  "60 a 64", "65 a 69", "70 a 74", "75 a 79", "80 y más", "Sin especificar"
)

deis_renal[, edad_etiqueta := factor(
  sub("^[0-9]{2}_", "", GRUPEDAD),
  levels = niveles_edad
)]

# ==============================================================================
# 17. GUARDAR LA BASE PROCESADA EN "datos/procesados/deis_renal.rds"
# ==============================================================================
# Al correr esta línea vas a exportar la base limpia lista para el Script 02.
saveRDS(
  object = deis_renal,
  file = here("datos", "procesados", "deis_renal.rds")
)

