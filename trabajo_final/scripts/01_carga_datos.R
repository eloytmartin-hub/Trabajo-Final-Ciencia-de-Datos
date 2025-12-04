# =============================================================================
# SCRIPT 01: CARGA Y VALIDACIÓN INICIAL DE DATOS
# =============================================================================

# Configuración inicial - Inicio de cada script
source(here::here("config", "parametros.R"))
source(here::here("functions", "carga_funciones.R"))
source(here::here("functions", "limpieza_funciones.R"))

# -----------------------------------------------------------------------------
# 1. CARGA DEL DATASET ORIGINAL y VALIDACIONES INICIALES
# -----------------------------------------------------------------------------

mensaje_proceso("Iniciando limpieza de datos")
# Cargar datos principales
kc_house <- cargar_datos("kc_house_data.csv", "raw")


# Validaciones iniciales
stopifnot("Datos individuales vacíos" = nrow(kc_house) > 0)

total_na <- sum(is.na(kc_house))
print(paste("Cantidad de datos faltantes:", total_na))


# dimensiones y observaciones del dataset 
print(head(kc_house))

mensaje_proceso("Estandarizando nombres de columnas")
kc_house <- limpiar_nombres(kc_house)

mensaje_proceso("Dimensiones y observaciones del dataset")
print("Dimensiones (Filas, Columnas):")

num_filas <- nrow(kc_house)
num_columnas <- ncol(kc_house)

print(paste("El dataset tiene", num_filas, "filas y", num_columnas, "columnas."))

total_observaciones <- nrow(kc_house)
print(paste("Total de observaciones en el dataset:", total_observaciones))

print(dim(kc_house))
print("Primeras 6 observaciones:")
print(head(kc_house))

#tipos de datos 
print(glimpse(kc_house))


# -----------------------------------------------------------------------------
# 2. COLUMNAS (VARIABLES) RELEVANTES 
# -----------------------------------------------------------------------------

# seleccionamos las columnas relevantes 

# creación de dos variables más 
kc_house_clean <- kc_house %>%  
  mutate(
    age = year(date) - yr_built, # creamos variable de antiguedad
    age = pmax(age, 0),
    renovated = ifelse(yr_renovated > 0, 1, 0), # variable dummy de si fue renovada o no en algun momento la casa
  )%>%
  select(
    id, date, price, sqft_living, bedrooms, bathrooms, condition, grade, view, 
    waterfront, zipcode, yr_built, age, yr_renovated, renovated,  
  )

# -----------------------------------------------------------------------------
# 3. VARIABLES DE UBICACIÓN
# -----------------------------------------------------------------------------

# 1. Crear el DataFrame de mapeo de ZIP code a Área y Región
# Este mapeo se ha generado en base a las reglas de Health Reporting Area (HRA)
# y la lista de ciudades/áreas proporcionadas en la descripción de las regiones de King County.
# Se ha utilizado el nombre del Área (HRA) de 'area_region.csv' que mejor corresponde al ZIP code.
# Se han respetado las reglas para ZIP codes de frontera:
# - 98133, 98177: North
# - 98056: South
# - 98059: East

zip_to_area_region_df <- data.frame(
  zipcode = c(98001, 98002, 98003, 98004, 98005, 98006, 98007, 98008, 98010, 98011, 98014, 98019, 98022, 98023, 98024, 98027, 98028, 98029, 98030, 98031, 98032, 98033, 98034, 98038, 98039, 98040, 98042, 98045, 98052, 98053, 98055, 98056, 98058, 98059, 98065, 98070, 98072, 98074, 98075, 98077, 98092, 98102, 98103, 98105, 98106, 98107, 98108, 98109, 98112, 98115, 98116, 98117, 98118, 98119, 98122, 98125, 98126, 98133, 98136, 98144, 98146, 98148, 98155, 98166, 98168, 98177, 98178, 98188, 98198, 98199),
  region = c('South', 'South', 'South', 'East', 'East', 'East', 'East', 'East', 'South', 'North', 'East', 'East', 'South', 'South', 'East', 'East', 'North', 'East', 'South', 'South', 'South', 'East', 'East', 'South', 'East', 'East', 'South', 'East', 'East', 'East', 'South', 'South', 'South', 'East', 'East', 'South', 'North', 'East', 'East', 'North', 'South', 'Seattle', 'Seattle', 'Seattle', 'Seattle', 'Seattle', 'Seattle', 'Seattle', 'Seattle', 'Seattle', 'Seattle', 'Seattle', 'Seattle', 'Seattle', 'Seattle', 'Seattle', 'Seattle', 'North', 'Seattle', 'Seattle', 'South', 'South', 'North', 'South', 'South', 'North', 'South', 'South', 'South', 'Seattle'),
  stringsAsFactors = FALSE
)

zip_to_area_region_df <- zip_to_area_region_df %>%
  mutate(region_num = as.numeric(factor(region)))

kc_house_clean$zipcode <- as.integer(kc_house_clean$zipcode)

kc_house_clean <- kc_house_clean %>%
  left_join(zip_to_area_region_df, by = "zipcode")

print(head(kc_house_clean))

# -----------------------------------------------------------------------------
# 4. EXPORTACIÓN DEL DATASET LIMPIO
# -----------------------------------------------------------------------------

mensaje_proceso("Estructura final del dataset transformado")
print(glimpse(kc_house_clean))  

guardar_datos_procesados(kc_house_clean, "kc_house_clean")



                      