# En functions/carga_funciones.R
#' Cargar datos con validación y logging
#' @param nombre_archivo nombre del archivo
#' @param carpeta carpeta donde buscar ('raw', 'processed', 'external')
#' @param encoding codificación del archivo
cargar_datos <- function(nombre_archivo, carpeta = "raw", encoding = "UTF-8") {
  
  # Construir ruta completa
  ruta_carpeta <- switch(carpeta,
                         "raw" = dir_data_raw,
                         "processed" = dir_data_processed, 
                         "external" = dir_data_external,
                         stop("Carpeta debe ser 'raw', 'processed' o 'external'")
  )
  
  ruta_completa <- file.path(ruta_carpeta, nombre_archivo)
  
  # Verificar que el archivo existe
  if (!file.exists(ruta_completa)) {
    stop("Archivo no encontrado: ", ruta_completa)
  }
  
  mensaje_proceso(paste("Cargando", nombre_archivo))
  
  # Detectar tipo de archivo y cargar apropiadamente
  extension <- tools::file_ext(nombre_archivo)
  
  datos <- switch(extension,
                  "csv" = read_csv(ruta_completa, locale = locale(encoding = encoding)),
                  "xlsx" = read_excel(ruta_completa),
                  "rds" = readRDS(ruta_completa),
                  "txt" = read_delim(ruta_completa, locale = locale(encoding = encoding)),
                  stop("Formato no soportado: ", extension)
  )
  
  # Información sobre los datos cargados
  mensaje_exito(paste("Cargado:", nrow(datos), "filas,", ncol(datos), "columnas"))
  
  return(datos)
}

#' Guardar datos procesados con validación
#' @param datos data.frame a guardar
#' @param nombre_archivo nombre sin extensión
guardar_datos_procesados <- function(datos, nombre_archivo) {
  
  # Agregar timestamp
  # timestamp <- format(Sys.time(), "%Y%m%d_%H%M")
  # nombre_completo <- paste0(timestamp, "_", nombre_archivo)
  
  # sin timestamp
  nombre_completo <- paste0(nombre_archivo)
  
  # Guardar en múltiples formatos
  ruta_csv <- file.path(dir_data_processed, paste0(nombre_completo, ".csv"))
  ruta_rds <- file.path(dir_data_processed, paste0(nombre_completo, ".rds"))
  
  write_csv(datos, ruta_csv)
  saveRDS(datos, ruta_rds)
  
  mensaje_exito(paste("Datos guardados:", nombre_completo))
  
  # Log de metadatos
  metadatos <- list(
    fecha_creacion = Sys.time(),
    filas = nrow(datos),
    columnas = ncol(datos),
    columnas_nombres = names(datos),
    archivo_origen = nombre_archivo
  )
  
  saveRDS(metadatos, file.path(dir_data_processed, paste0(nombre_completo, "_metadata.rds")))
}



#' Guardar tablas de resultados en outputs/tables (Sin fecha ni timestamp)
#' @param tabla data.frame a guardar
#' @param nombre_archivo nombre exacto del archivo, sin extensión (ej: "resumen_price_general")
guardar_tabla_output <- function(tabla, nombre_archivo) {
  
  # El nombre completo del archivo es exactamente el que se pasa + ".csv"
  nombre_completo <- paste0(nombre_archivo, ".csv")
  
  # La ruta es fija a outputs/tables
  ruta_csv <- file.path(here::here("outputs", "tables"), nombre_completo)
  
  # write_csv es la función que guarda el CSV
  write_csv(tabla, ruta_csv) 
  
  mensaje_exito(paste("Tabla guardada:", nombre_completo, "en outputs/tables."))
}