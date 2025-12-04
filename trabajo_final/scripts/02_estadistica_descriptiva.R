# =============================================================================
# SCRIPT 02: ESTADÍSTICA DESCRIPTIVA
# =============================================================================

source(here::here("config", "parametros.R"))
source(here::here("functions", "carga_funciones.R"))
source(here::here("functions", "visualizacion_funciones.R")) 
source(here::here("functions", "limpieza_funciones.R"))

mensaje_proceso("Iniciando exploración y estadística descriptiva")

## carga de datos

kc_house_clean <- cargar_datos("kc_house_clean.csv", "processed")

# -----------------------------------------------------------------------------
# 1. MEDIDAS DE TENDENCIA CENTRAL Y DISPERSIÓN
# -----------------------------------------------------------------------------

estadistica_descriptiva_price <- kc_house_clean %>%
  summarise(
    N = n(), #observaciones coinciden con el script 1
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
print(estadistica_descriptiva_price) 

get_mode <- function(x) { 
  x <- x[!is.na(x)] 

  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

mean_median_mode_otros <- kc_house_clean %>%
  summarise(
    media_antiguedad = mean(age),
    moda_antiguedad = get_mode(age),
    media_habitaciones = mean(bedrooms),
    moda_habitaciones = get_mode(bedrooms)
  )
print(mean_median_mode_otros)

guardar_tabla_output



# -----------------------------------------------------------------------------
# 2. COMPARACIÓN DE MEDIAS POR GRUPOS (WATERFRONT 0 o 1)
# -----------------------------------------------------------------------------
mean_median_total_waterfront <- kc_house_clean %>%
  mutate(
    waterfront = case_when(
      waterfront == 1 ~ "Con vista al mar",
      waterfront == 0 ~ "Sin vista al mar",
    )
  ) %>%
 # Agrupar la columna descriptiva
  group_by(waterfront) %>%
  summarise(
    n = n(),
    precio_promedio = mean(price),
    precio_mediano = median(price),
    precio_total = sum(price),
    .groups = "drop"
  )
print(mean_median_total_waterfront)
guardar_datos_procesados(mean_median_total_waterfront, "mean_median_total_waterfront")


conteo_waterfront_region <- kc_house_clean %>%
  filter(waterfront == 1) %>%
  group_by(region) %>%
  summarise(
    N_waterfront = n(),
    .groups = "drop"
  )

print(conteo_waterfront_region)



# -----------------------------------------------------------------------------
# 3. COMPARACIÓN POR REGIÓN
# -----------------------------------------------------------------------------

mensaje_proceso("Calculando Media, Mediana y N del precio agrupados por Región Geográfica.")

price_mean_region <- kc_house_clean %>%
  group_by(region) %>%
  summarise(
    N = n(),
    precio_promedio = mean(price, na.rm = TRUE),
    precio_mediano = median(price, na.rm = TRUE),
    .groups = "drop"
  )

print(price_mean_region)
guardar_datos_procesados(price_mean_region, "price_mean_region")



mean_median_familiar_house <- kc_house_clean %>%
  filter(bedrooms %in% c(3, 4)) %>%
  group_by(region) %>%
  summarise(
    N = n(),
    precio_promedio = mean(price, na.rm = TRUE),
    precio_mediano = median(price, na.rm = TRUE),
    .groups = "drop"
  )

print(mean_median_familiar_house)

# -----------------------------------------------------------------------------
# 4. DISTRIBUCIÓN DE VIVIENDAS CON ACCESO AL MAR SEGUN MATERIALES Y CALIDAD
# -----------------------------------------------------------------------------

conteo_waterfront_grade <- kc_house_clean %>%
  filter(waterfront == 1) %>%
  group_by(grade) %>%
  summarise(
    N_waterfront = n(),
    .groups = "drop"
  )
print(conteo_waterfront_grade)

conteo_waterfront_condition <- kc_house_clean %>%
  filter(waterfront == 1) %>%
  group_by(condition) %>%
  summarise(
    N_waterfront = n(),
    .groups = "drop"
  )
print(conteo_waterfront_condition)


kc_house_clean<- kc_house_clean %>%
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
# 6. DISTRIBUCIÓN DE VIVIENDAS CON ACCESO AL MAR SEGUN MATERIALES Y CALIDAD 
# -----------------------------------------------------------------------------

mensaje_proceso("Contando el N° de viviendas Waterfront (1) por la nueva categoría de GRADE_F.")

conteo_waterfront_grade_f <- kc_house_clean%>%
  filter(waterfront == 1) %>%
  group_by(grade_f) %>%
  summarise(
    N_waterfront = n(),
    .groups = "drop"
  )%>%
  arrange(desc(N_waterfront))

print(conteo_waterfront_grade_f)
guardar_datos_procesados(conteo_waterfront_grade_f, "conteo_waterfront_grade_f")

mensaje_proceso("Contando el N° de viviendas Waterfront (1) por la nueva categoría de CONDITION_F.")

conteo_waterfront_condition_f <- kc_house_clean %>%
  filter(waterfront == 1) %>%
  group_by(condition_f) %>%
  summarise(
    N_waterfront = n(),
    .groups = "drop"
  )%>%
  arrange(desc(N_waterfront))

print(conteo_waterfront_condition_f)
guardar_datos_procesados(conteo_waterfront_condition_f, "conteo_waterfront_condition_f")


# -----------------------------------------------------------------------------
# 7. COMPARACIÓN IQR y Rango
# -----------------------------------------------------------------------------


kc_house_clean %>%
  mutate(
    q1 = quantile(price, 0.25),
    q3 = quantile(price, 0.75),
    iqr = IQR(price),
    limite_inf = q1 - 1.5 * iqr,
    limite_sup = q3 + 1.5 * iqr,
    es_outlier = price < limite_inf | price > limite_sup,
    tipo_outlier = case_when(
      price < limite_inf ~ "Outlier bajo",
      price> limite_sup ~ "Outlier alto",
      TRUE ~ "Normal"
    )
  ) %>%
  count(tipo_outlier) %>%
  mutate(porcentaje = round(100 * n / sum(n), 1))


# comparación rango - IQR
kc_house_clean %>%
  summarise(
    rango_total = max(price) - min(price),
    IQR = IQR(price),
    
    ratio = rango_total / IQR,
  
    descripcion = paste0(
      "El rango total es ", round(ratio, 1),
      " veces más grande que el IQR"
    )
  ) %>%
  select(rango_total, IQR, descripcion)



# -----------------------------------------------------------------------------
# 8. COMPARACIÓN DE MEDIAS POR GRUPOS (CONDITION Y GRADE)
# -----------------------------------------------------------------------------

mensaje_proceso("Calculando Media y mediana por nivel de condición de la vivienda.")

mean_median_condition <- kc_house_clean %>%
  group_by(condition_f) %>%
  summarise(
    N = n(),
    precio_promedio = mean(price, na.rm = TRUE),
    precio_mediano = median(price, na.rm = TRUE),
    .groups = "drop"
  )
print(mean_median_condition)
guardar_tabla_output(mean_median_condition, "mean_median_condition")

mensaje_proceso("Calculando media y mediana por calidad de materiales")

mean_median_grade <- kc_house_clean %>%
  group_by(grade_f) %>%
  summarise(
    N = n(),
    precio_promedio = mean(price, na.rm = TRUE),
    precio_mediano = median(price, na.rm = TRUE),
    .groups = "drop"
  )
print(mean_median_grade)
guardar_tabla_output(mean_median_grade, "mean_median_grade")



# -----------------------------------------------------------------------------
# 9. IQR: SQFT, BEEDROMS, BATHROOMS
# -----------------------------------------------------------------------------

kc_house_clean %>%
  mutate(
    q1 = quantile(sqft_living, 0.25),
    q3 = quantile(sqft_living, 0.75),
    iqr = IQR(sqft_living),
    limite_inf = q1 - 1.5 * iqr,
    limite_sup = q3 + 1.5 * iqr,
    es_outlier = sqft_living < limite_inf | sqft_living > limite_sup,
    tipo_outlier = case_when(
      sqft_living < limite_inf ~ "Outlier bajo",
      sqft_living > limite_sup ~ "Outlier alto",
      TRUE ~ "Normal"
    )
  ) %>%
  count(tipo_outlier) %>%
  mutate(porcentaje = round(100 * n / sum(n), 1))

kc_house_clean %>%
  mutate(
    q1 = quantile(bedrooms, 0.25),
    q3 = quantile(bedrooms, 0.75),
    iqr = IQR(bedrooms),
    limite_inf = q1 - 1.5 * iqr,
    limite_sup = q3 + 1.5 * iqr,
    es_outlier = bedrooms < limite_inf | bedrooms > limite_sup,
    tipo_outlier = case_when(
      bedrooms < limite_inf ~ "Outlier bajo",
      bedrooms > limite_sup ~ "Outlier alto",
      TRUE ~ "Normal"
    )
  ) %>%
  count(tipo_outlier) %>%
  mutate(porcentaje = round(100 * n / sum(n), 1))

kc_house_clean %>%
  mutate(
    q1 = quantile(bathrooms, 0.25),
    q3 = quantile(bathrooms, 0.75),
    iqr = IQR(bathrooms),
    limite_inf = q1 - 1.5 * iqr,
    limite_sup = q3 + 1.5 * iqr,
    es_outlier = bathrooms < limite_inf | bathrooms > limite_sup,
    tipo_outlier = case_when(
      bathrooms < limite_inf ~ "Outlier bajo",
      bathrooms > limite_sup ~ "Outlier alto",
      TRUE ~ "Normal"
    )
  ) %>%
  count(tipo_outlier) %>%
  mutate(porcentaje = round(100 * n / sum(n), 1))

# -----------------------------------------------------------------------------
# 10. TAMAÑO PROMEDIO SEGÚN REGIÓN
# -----------------------------------------------------------------------------

mensaje_proceso("Calculando el tamaño promedio (sqft_living) y N agrupados por Región Geográfica.")

sqft_by_region <- kc_house_clean %>%
  group_by(region) %>%
  summarise(
    N = n(),
    sqft_promedio = mean(sqft_living, na.rm = TRUE),
    .groups = "drop"
  )

print(sqft_by_region)
guardar_datos_procesados(sqft_by_region ,"sqft_by_region")


# las viviendas en la región East son en promedio más grandes que en las otras regiones 


# -----------------------------------------------------------------------------
# 15. ASIMETRIA Y CURTOSIS
# -----------------------------------------------------------------------------


kc_house_clean %>%
  summarise(
    asimetria = skewness(price),
    curtosis = kurtosis(price)
  )

# Asimetría = 4.02 -> cuando A > 0 --> Asimetría positiva
# datos concentrados a la izquierda de la distribución
# asimetría positiva fuerte 
# curtosis = 37.6 
# leptocurtica fuerte -> colas muy pesadas y pico agudo

# -----------------------------------------------------------------------------
# GRAFICO 7: VISUALIZACIÓN: HISTOGRAMA Y DISTRIBUCIÓN:
# -----------------------------------------------------------------------------

mensaje_proceso("Graficando el Histograma y la Densidad de PRICE.")

plot_hist_price <- kc_house_clean %>%
  ggplot(aes(x = price)) +
  # Histograma: Usamos after_stat(density) para que la barra se ajuste a la curva de densidad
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
  # Formato del eje X en dólares
  scale_x_continuous(
    labels = scales::dollar_format(), 
    limits = c(0, quantile(kc_house_clean$price, 0.99))
  ) +
  labs(
    title = "Distribución del Precio de Venta (Price)",
    subtitle = paste0("Distribución con Fuerte Asimetría Positiva (Skewness: 4.02)"),
    x = "Precio (USD)",
    y = "Densidad"
  ) +
  tema_proyecto()

guardar_grafico(plot_hist_price, "grafico_07_histograma_price")

mensaje_exito("Histograma de Precio guardado en outputs/figures.")


# -----------------------------------------------------------------------------
# GRAFICO 8: HISTOGRAMA CON MEDIA (ROJO) Y MEDIANA (VERDE)
# -----------------------------------------------------------------------------

mensaje_proceso("Generando Histograma comparando Media y Mediana.")

mean_price <- mean(kc_house_clean$price)
median_price <- median(kc_house_clean$price)

plot_hist_comparison <- kc_house_clean %>%
  ggplot(aes(x = price)) +

  geom_histogram(
    bins = 50, 
    fill = colores_proyecto["primario"], 
    color = "white"
  ) +

  geom_vline(
    aes(xintercept = median_price, 
        linetype = "Mediana"), 
    color = "green", 
    linewidth = 1.2
  ) +
  
  geom_vline(
    aes(xintercept = mean_price, 
        linetype = "Media"), 
    color = "red", 
    linewidth = 1.2
  ) +
  
  scale_x_continuous(
    labels = scales::dollar_format(), 

    limits = c(0, quantile(kc_house_clean$price, 0.99))
  ) +

  scale_linetype_manual(
    name = "Medida de tendencia central", 
    values = c("Media" = "solid", "Mediana" = "dashed"),
    guide = guide_legend(override.aes = list(color = c("red", "green"))) 
  ) +
  labs(
    title = "Histograma: Asimetría positiva fuerte",
    subtitle = "Los datos están concentrados a la izquierda de la distribución y hay algunos pocos precios de viviendas extremadamente altos",
    x = "Precio (USD)",
    y = "Frecuencia"
  ) +
  tema_proyecto()

guardar_grafico(plot_hist_comparison, "grafico_08_histograma_price_mean_median")

mensaje_exito("Histograma con Media y Mediana guardado en outputs/figures.")


