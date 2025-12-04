# =============================================================================
# SCRIPT 04: BOXPLOT Y LIMPIEZA DE OUTLIERS
# =============================================================================

source(here::here("config", "parametros.R"))
source(here::here("functions", "carga_funciones.R"))
source(here::here("functions", "visualizacion_funciones.R")) 
source(here::here("functions", "limpieza_funciones.R"))

mensaje_proceso("Cargando datos procesados del Script 01")
kc_house_clean <- cargar_datos("kc_house_clean.csv", "processed")

# =============================================================================
# 1. OUTLIERS: PRICE
# =============================================================================


conteo_outliers_price <- kc_house_clean %>%
  mutate(
    q1 = quantile(price, 0.25, na.rm = TRUE),
    q3 = quantile(price, 0.75, na.rm = TRUE),
    iqr = IQR(price, na.rm = TRUE),
    limite_inf = q1 - 1.5 * iqr,
    limite_sup = q3 + 1.5 * iqr,
    es_outlier = price < limite_inf | price > limite_sup,
    tipo_outlier = case_when(
      price < limite_inf ~ "Outlier bajo",
      price > limite_sup ~ "Outlier alto",
      TRUE ~ "Normal"
    )
  ) %>%
  count(tipo_outlier) %>%
  mutate(porcentaje = round(100 * n / sum(n), 1))

print(conteo_outliers_price)


Q1_price    <- quantile(kc_house_clean$price, 0.25, na.rm = TRUE)
Q3_price    <- quantile(kc_house_clean$price, 0.75, na.rm = TRUE)
IQR_price   <- Q3_price - Q1_price
L_sup_price <- Q3_price + 1.5 * IQR_price
L_inf_price <- Q1_price - 1.5 * IQR_price


n_outliers_price   <- sum(kc_house_clean$price < L_inf_price | kc_house_clean$price > L_sup_price)
porc_outliers_price <- round(100 * n_outliers_price / nrow(kc_house_clean), 2)

# =============================================================================
# GRAFICO 09: BOXPLOT PRICE (CON OUTLIERS)
# =============================================================================

mensaje_proceso("Generando boxplot de PRICE con valores atípicos incluidos.")

boxplot_con_outliers <- kc_house_clean %>%
  ggplot(aes(x = "", y = price)) +
  geom_boxplot(
    fill = colores_proyecto["primario"],
    colour = colores_proyecto["gris_oscuro"],
    width = 0.3,
    outlier.size = 1.5,
    outlier.alpha = 0.6
  ) +
  scale_y_continuous(
    labels = scales::label_dollar(prefix = "$", big.mark = ",")
  ) +
  labs(
    title = "Distribución del precio de las viviendas (con valores atípicos)",
    subtitle = paste0(
      "Los puntos marcados como outliers representan ", n_outliers_price, " observaciones (",
      porc_outliers_price, "% del total) según la regla de 1.5 * IQR.\n",
      "Se observa una fuerte dispersión en la cola alta de precios."
    ),
    x = NULL,
    y = "Precio de venta (USD)"
  ) +
  tema_proyecto()

guardar_grafico(boxplot_con_outliers, "grafico_09_boxplot_price_con_outliers")
mensaje_exito("Se guardó el Boxplot de PRICE con outliers.")

# =============================================================================
# 3. OUTLIERS: BEDROOMS
# =============================================================================

conteo_outliers_bedrooms <- kc_house_clean %>%
  mutate(
    q1 = quantile(bedrooms, 0.25, na.rm = TRUE),
    q3 = quantile(bedrooms, 0.75, na.rm = TRUE),
    iqr = IQR(bedrooms, na.rm = TRUE),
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

print(conteo_outliers_bedrooms)

Q1_bedrooms    <- quantile(kc_house_clean$bedrooms, 0.25, na.rm = TRUE)
Q3_bedrooms    <- quantile(kc_house_clean$bedrooms, 0.75, na.rm = TRUE)
IQR_bedrooms   <- Q3_bedrooms - Q1_bedrooms
L_sup_bedrooms <- Q3_bedrooms + 1.5 * IQR_bedrooms
L_inf_bedrooms <- Q1_bedrooms - 1.5 * IQR_bedrooms

# =============================================================================
# GRAFICO 10: Boxplot Bedroom con outliers
# =============================================================================
mensaje_proceso("Generando boxplot de BEDROOMS con outliers.")


n_outliers_bedrooms <- sum(kc_house_clean$bedrooms < L_inf_bedrooms | 
                             kc_house_clean$bedrooms > L_sup_bedrooms)
porc_outliers_bedrooms <- round(100 * n_outliers_bedrooms / nrow(kc_house_clean), 2)

boxplot_bedrooms_con_outliers <- kc_house_clean %>%
  ggplot(aes(x = "", y = bedrooms)) +
  geom_boxplot(
    fill = colores_proyecto["primario"],
    colour = colores_proyecto["gris_oscuro"],
    width = 0.35,
    outlier.size = 1.6,
    outlier.alpha = 0.6
  ) +
  labs(
    title = "Distribución de dormitorios (con outliers)",
    subtitle = paste0("Se detectaron ", n_outliers_bedrooms, " outliers (",
                      porc_outliers_bedrooms, "% del total) según la regla de 1.5 * IQR."),
    x = NULL,
    y = "Cantidad de dormitorios"
  ) +
  tema_proyecto()

guardar_grafico(boxplot_bedrooms_con_outliers, "grafico_10_boxplot_bedrooms_con_outliers")
mensaje_exito("Boxplot BEDROOMS con outliers guardado.")




# =============================================================================
# 4. OUTLIERS: BATHROOMS
# =============================================================================

conteo_outliers_bathrooms <- kc_house_clean %>%
  mutate(
    q1 = quantile(bathrooms, 0.25, na.rm = TRUE),
    q3 = quantile(bathrooms, 0.75, na.rm = TRUE),
    iqr = IQR(bathrooms, na.rm = TRUE),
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

print(conteo_outliers_bathrooms)

Q1_bathrooms    <- quantile(kc_house_clean$bathrooms, 0.25, na.rm = TRUE)
Q3_bathrooms    <- quantile(kc_house_clean$bathrooms, 0.75, na.rm = TRUE)
IQR_bathrooms   <- Q3_bathrooms - Q1_bathrooms
L_sup_bathrooms <- Q3_bathrooms + 1.5 * IQR_bathrooms
L_inf_bathrooms <- Q1_bathrooms - 1.5 * IQR_bathrooms


# =============================================================================
# GRAFICO 11: Boxplot Bathroom con outliers
# =============================================================================

mensaje_proceso("Generando boxplot de BATHROOMS con outliers.")


n_outliers_bathrooms <- sum(kc_house_clean$bathrooms < L_inf_bathrooms | 
                              kc_house_clean$bathrooms > L_sup_bathrooms)
porc_outliers_bathrooms <- round(100 * n_outliers_bathrooms / nrow(kc_house_clean), 2)

boxplot_bathrooms_con_outliers <- kc_house_clean %>%
  ggplot(aes(x = "", y = bathrooms)) +
  geom_boxplot(
    fill = colores_proyecto["primario"],
    colour = colores_proyecto["gris_oscuro"],
    width = 0.35,
    outlier.size = 1.6,
    outlier.alpha = 0.6
  ) +
  labs(
    title = "Distribución de baños (con outliers)",
    subtitle = paste0(
      "Se detectaron ", n_outliers_bathrooms, " outliers (",
      porc_outliers_bathrooms, "% del total) según la regla de 1.5 * IQR."
    ),
    x = NULL,
    y = "Cantidad de baños"
  ) +
  tema_proyecto()

guardar_grafico(boxplot_bathrooms_con_outliers, "grafico_11_boxplot_bathrooms_con_outliers")
mensaje_exito("Boxplot BATHROOMS con outliers guardado.")


# =============================================================================
# 5. EXPORTACIÓN DE BASE SIN OUTLIERS
# =============================================================================

mensaje_proceso("Filtrando la base de datos para eliminar outliers en Price, Bedrooms y Bathrooms.")

kc_house_no_outliers <- kc_house_clean %>%
  filter(
    price    >= L_inf_price    & price    <= L_sup_price,
    bedrooms >= L_inf_bedrooms & bedrooms <= L_sup_bedrooms,
    bathrooms>= L_inf_bathrooms& bathrooms<= L_sup_bathrooms
  )


n_outliers <- nrow(kc_house_clean) - nrow(kc_house_no_outliers)
porc_outliers <- round(100 * n_outliers / nrow(kc_house_clean), 2)

guardar_datos_procesados(kc_house_no_outliers, "kc_house_no_outliers")
mensaje_exito("Datos sin outliers guardados correctamente (kc_house_no_outliers).")


# =============================================================================
# GRAFICO 12: BOXPLOT SIN OUTLIERS: PRICE, Bathroom and Bedroom
# =============================================================================

mensaje_proceso("Generando boxplot de PRICE sin outliers.")

boxplot_sin_outliers <- kc_house_no_outliers %>%
  ggplot(aes(x = "", y = price)) +
  geom_boxplot(
    fill = colores_proyecto["primario"],
    colour = colores_proyecto["gris_oscuro"],
    width = 0.3,
    outlier.shape = NA
  ) +
  scale_y_continuous(
    labels = scales::label_dollar(prefix = "$", big.mark = ",")
  ) +
  labs(
    title = "Distribución del precio de las viviendas sin valores atípicos",
    subtitle = paste0(
      "Se excluyeron ", n_outliers, " observaciones (",
      porc_outliers, "% del total) por valores extremos en precio, dormitorios o baños.\n",
      "El boxplot resume el comportamiento 'típico' de los precios sin la influencia de outliers."
    ),
    x = NULL,
    y = "Precio de venta (USD)"
  ) +
  tema_proyecto()

guardar_grafico(boxplot_sin_outliers, "grafico_12_boxplot_price_sin_outliers")
mensaje_exito("Se guardó el Boxplot de PRICE sin outliers.")



