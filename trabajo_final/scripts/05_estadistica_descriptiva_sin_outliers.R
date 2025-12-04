# =============================================================================
# SCRIPT 05: ESTADÌSTICA DESCRIPTIVA SIN OUTLIERS
# =============================================================================

source(here::here("config", "parametros.R"))
source(here::here("functions", "carga_funciones.R"))
source(here::here("functions", "visualizacion_funciones.R")) 
source(here::here("functions", "limpieza_funciones.R"))

mensaje_proceso("Iniciando exploración y estadística descriptiva")


kc_house_no_outliers <- cargar_datos("kc_house_no_outliers.csv", "processed")

glimpse(kc_house_no_outliers)

# -----------------------------------------------------------------------------
# 1. MEDIDAS DE TENDENCIA CENTRAL Y DISPERSIÓN
# -----------------------------------------------------------------------------

estadistica_descriptiva_price_sin_outliers <- kc_house_no_outliers %>%
  summarise(
    N = n(), 
    Media = mean(price),
    Mediana = median(price),
    Min = min(price),
    Max = max(price),
    rango = max(price) - min(price),
    Q1 = quantile(price, 0.25),
    Q2 = median(price),
    Q3 = quantile(price, 0.75),
    IQR = Q3 - Q1,
    Varianza = var(price),
    SD = sd(price),  
    Coeficiente_variación = sd(price)/mean(price)
  )
print(estadistica_descriptiva_price_sin_outliers) 


# -----------------------------------------------------------------------------
# 2. COMPARACIÓN DE MEDIAS POR GRUPOS (WATERFRONT 0 o 1)
# -----------------------------------------------------------------------------

kc_house_no_outliers %>%
  
  mutate(
    waterfront = case_when(
      waterfront == 1 ~ "Con vista al mar",
      waterfront == 0 ~ "Sin vista al mar",
    )
  ) %>%
  
  group_by(waterfront) %>%
  summarise(
    n = n(),
    precio_promedio = mean(price),
    precio_total = sum(price),
    precio_mediano = median(price),
    .groups = "drop"
  )


conteo_waterfront_region_no_outliers <- kc_house_no_outliers %>%
  filter(waterfront == 1) %>%
  group_by(region) %>%
  summarise(
    N_waterfront = n(),
    .groups = "drop"
  )

print(conteo_waterfront_region_no_outliers)

#al quitar outliers nos quedamos sin observaciones en la región north, East y Seattle se reducen a 2 y 3 respectivamente
# perdemos demasiadas observaciones

# -----------------------------------------------------------------------------
# 3. COMPARACIÓN POR REGIÓN
# -----------------------------------------------------------------------------

mensaje_proceso("Calculando Media, Mediana y N del precio agrupados por Región Geográfica.")

price_mean_region_no_outliers <- kc_house_no_outliers %>%
  group_by(region) %>%
  summarise(
    N = n(),
    precio_promedio = mean(price, na.rm = TRUE),
    precio_mediano = median(price, na.rm = TRUE),
    .groups = "drop"
  )

print(price_mean_region_no_outliers)

mean_median_familiar_house_no_outliers <- kc_house_no_outliers%>%
  filter(bedrooms %in% c(3, 4)) %>%
  group_by(region) %>%
  summarise(
    N = n(),
    precio_promedio = mean(price, na.rm = TRUE),
    precio_mediano = median(price, na.rm = TRUE),
    .groups = "drop"
  )

print(mean_median_familiar_house_no_outliers)


# -----------------------------------------------------------------------------
# 4. DISTRIBUCIÓN DE VIVIENDAS CON ACCESO AL MAR SEGUN MATERIALES Y CALIDAD
# -----------------------------------------------------------------------------

mensaje_proceso("Calculando medias de precio solo para viviendas con Waterfront, agrupando por Grade y Condition.")

conteo_waterfront_grade_no_outliers <- kc_house_no_outliers %>%
  filter(waterfront == 1) %>%
  group_by(grade) %>%
  summarise(
    N_waterfront = n(),
    .groups = "drop"
  )
print(conteo_waterfront_grade_no_outliers)

conteo_waterfront_condition_no_outliers <- kc_house_no_outliers %>%
  filter(waterfront == 1) %>%
  group_by(condition) %>%
  summarise(
    N_waterfront = n(),
    .groups = "drop"
  )
print(conteo_waterfront_condition_no_outliers)


## Delimitando categorias 

kc_house_no_outliers <- kc_house_no_outliers %>%
  mutate(
    materiales = case_when(
      grade == 1 ~ 'Low Quality',  
      grade == 2 ~ 'Low Quality', 
      grade == 3 ~ 'Low Quality',  
      grade == 4 ~ 'Low Quality',  
      grade == 5 ~ 'Low Quality',  
      grade == 6 ~ 'Low Quality',  
      grade == 7 ~ 'Average',  
      grade == 8 ~ 'Average',  
      grade == 9 ~ 'High quality',  
      grade == 10 ~ 'High quality',  
      grade == 11 ~ 'Custom design', 
      grade == 12 ~ 'Custom design',
      grade == 13 ~ 'Custom design'
    ),
    grade_f = factor(
      materiales),
    
    # condition
    calidad = case_when(
      condition == 1 ~ 'Poor- Worn out',
      condition == 2 ~ 'Fair- Badly worn',
      condition == 3 ~ 'Average',
      condition == 4 ~ 'Good',
      condition == 5 ~ 'Very Good',
      TRUE ~ 'Unknown'
    ),
    condition_f = factor(calidad)
  )

mensaje_exito("Variables categóricas grade_f y condition_f creadas.")


# -----------------------------------------------------------------------------
# 6. DISTRIBUCIÓN DE VIVIENDAS CON ACCESO AL MAR SEGUN MATERIALES Y CALIDAD (nuevo)
# -----------------------------------------------------------------------------

mensaje_proceso("Contando el N° de viviendas Waterfront (1) por la nueva categoría de GRADE_F.")

conteo_waterfront_grade_f_no_outliers <- kc_house_no_outliers %>%
  filter(waterfront == 1) %>%
  group_by(grade_f) %>%
  summarise(
    N_waterfront = n(),
    .groups = "drop"
  )%>%
  arrange(desc(N_waterfront))

print(conteo_waterfront_grade_f_no_outliers)

mensaje_proceso("Contando el N° de viviendas Waterfront (1) por la nueva categoría de CONDITION_F.")

conteo_waterfront_condition_f_no_outliers <- kc_house_no_outliers %>%
  filter(waterfront == 1) %>%
  group_by(condition_f) %>%
  summarise(
    N_waterfront = n(),
    .groups = "drop"
  )%>%
  arrange(desc(N_waterfront))

print(conteo_waterfront_condition_f_no_outliers)


# -----------------------------------------------------------------------------
# 7. COMPARACIÓN DE MEDIAS POR GRUPOS (CONDITION Y GRADE)
# -----------------------------------------------------------------------------

mensaje_proceso("Calculando Media y mediana por nivel de condición de la vivienda.")

mean_median_condition_no_outliers <- kc_house_no_outliers %>%
  group_by(condition_f) %>%
  summarise(
    N = n(),
    precio_promedio = mean(price, na.rm = TRUE),
    precio_mediano = median(price, na.rm = TRUE),
    .groups = "drop"
  )
print(mean_median_condition_no_outliers)


mensaje_proceso("Calculando media y mediana por calidad de materiales")

mean_median_grade_no_outliers <- kc_house_no_outliers  %>%
  group_by(grade_f) %>%
  summarise(
    N = n(),
    precio_promedio = mean(price, na.rm = TRUE),
    precio_mediano = median(price, na.rm = TRUE),
    .groups = "drop"
  )
print(mean_median_grade_no_outliers)




# -----------------------------------------------------------------------------
# ASIMETRIA Y CURTOSIS
# -----------------------------------------------------------------------------

### Graficar histograma y distribución -> ¿Tiene asimetría positiva? 

kc_house_no_outliers %>%
  summarise(
    asimetria = skewness(price),
    curtosis = kurtosis(price)
  )

# Asimetría = 0.752 -> cuando A > 0 --> Asimetría positiva
# datos concentrados a la izquierda de la distribución
# asimetría positiva moderada
# curtosis = 3.03
# leptocurtica leve -> colas ligeramente más pesadas y pico más pronunciado de lo normal


# -----------------------------------------------------------------------------
# GRAFICO 13: HISTOGRAMA Y DISTRIBUCIÓN (SIN OUTLIERS)
# -----------------------------------------------------------------------------

mensaje_proceso("Generando Histograma y Densidad sin Outliers.")

# Calculamos la media para el subtítulo
mean_price_no_outliers <- mean(kc_house_no_outliers$price)

plot_hist_price_no_outliers <- kc_house_no_outliers %>%
  ggplot(aes(x = price)) +
  geom_histogram(
    aes(y = after_stat(density)), 
    bins = 50, 
    fill = colores_proyecto["primario"], 
    color = "white"
  ) +
  geom_density(
    linewidth = 1.2, 
    color = colores_proyecto["secundario"] 
  ) +
  scale_x_continuous(
    labels = scales::dollar_format()
  ) +
  labs(
    title = "Distribución del Precio de Venta (Sin Outliers)",
    subtitle = paste0("La distribución ahora es mucho más simétrica (Media: $", 
                      format(round(mean_price_no_outliers, 0), big.mark = ",", scientific = FALSE), ")"),
    x = "Precio (USD)",
    y = "Densidad"
  ) +
  tema_proyecto()

guardar_grafico(plot_hist_price_no_outliers, "grafico_13_distribucion_price_sin_outliers")

mensaje_exito("Histograma de Distribución sin Outliers guardado.")

# -----------------------------------------------------------------------------
# GRAFICO 14: HISTOGRAMA CON MEDIA (ROJA) Y MEDIANA (VERDE)
# -----------------------------------------------------------------------------

mensaje_proceso("Generando Histograma comparando Media y Mediana sin Outliers.")

# Calculamos los nuevos valores de media y mediana
mean_price_no_outliers <- mean(kc_house_no_outliers$price)
median_price_no_outliers <- median(kc_house_no_outliers$price)

plot_hist_comparison_no_outliers <- kc_house_no_outliers %>%
  ggplot(aes(x = price)) +
  geom_histogram(
    bins = 50, 
    fill = colores_proyecto["primario"], 
    color = "white"
  ) +
  # Linea para la Mediana (Verde)
  geom_vline(
    aes(xintercept = median_price_no_outliers, 
        linetype = "Mediana"), 
    color = "green", 
    linewidth = 1.2
  ) +
  # Linea para la Media (Roja)
  geom_vline(
    aes(xintercept = mean_price_no_outliers, 
        linetype = "Media"), 
    color = "red", 
    linewidth = 1.2
  ) +
  # Escalas y formato
  scale_x_continuous(
    labels = scales::dollar_format()
  ) +
  scale_linetype_manual(
    name = "Medida de tendencia central", 
    values = c("Media" = "solid", "Mediana" = "dashed"),
    guide = guide_legend(override.aes = list(color = c("red", "green")))
  ) +
  labs(
    title = "Distribución de Precios: Media vs. Mediana (Sin Outliers)",
    subtitle = "La eliminación de Outliers resultó en una distribución mucho más simétrica.",
    x = "Precio (USD)",
    y = "Frecuencia"
  ) +
  tema_proyecto()

guardar_grafico(plot_hist_comparison_no_outliers, "grafico_14_histograma_media_mediana_sin_outliers")

mensaje_exito("Histograma con Media y Mediana sin Outliers guardado.")



# -----------------------------------------------------------------------------
# CONCLUSIONES 
# -----------------------------------------------------------------------------


# No parece válido sacar los outliers del precio porque estamos perdiendo alrededor del 60% de las casas con vista al mar
# no parece algo que sea aleatorio, de las mil observaciones que perdemos de 21mil estamos perdiend casi todas las que tienen vista al mar
# indicio de que podría ser un indicador de lujo tener vista al mar (waterfront = 1)



# -----------------------------------------------------------------------------
# 8. OBSERVACIONES PROBLEMATICAS
# -----------------------------------------------------------------------------
kc_house_clean <- cargar_datos("kc_house_clean.csv", "processed")
max(kc_house_clean$bedrooms)
# observación con 33 habitaciones

min(kc_house_clean$bedrooms)
min(kc_house_clean$bathrooms)



mensaje_proceso("Eliminando observaciones anómalas, sin baños o  sin habitaciones")

# El resultado del filtrado se asigna a una nueva variable para mantener la base original
kc_house_inferencia <- kc_house_clean %>%
  filter(
    bedrooms != 33,
    bedrooms != 0,
    bathrooms != 0
  )

# Reporte final de la limpieza de anomalías
n_original <- nrow(kc_house_clean)
n_filtrado <- nrow(kc_house_inferencia)
n_eliminados <- n_original - n_filtrado

mensaje_exito(paste0("Total de observaciones eliminadas: ", n_eliminados))
mensaje_exito(paste0("La nueva base tiene ", n_filtrado, " observaciones."))

# -----------------------------------------------------------------------------
# 9. BASE FINAL PARA EL TRABAJO ECONOMÉTRICO  
# -----------------------------------------------------------------------------

mensaje_proceso("Guardando la base de datos para el trabajo econométrico")

# nueva nomenclatura
guardar_datos_procesados(kc_house_inferencia, "kc_house_inferencia")

mensaje_exito("La base 'kc_house_inferencia' ha sido guardada exitosamente en data/processed.")

