# =============================================================================
# SCRIPT 03: VISUALIZACIÓN ESTADÍSTICA DESCRIPTIVA
# =============================================================================

source(here::here("config", "parametros.R"))
source(here::here("functions", "carga_funciones.R"))
source(here::here("functions", "visualizacion_funciones.R")) 
source(here::here("functions", "limpieza_funciones.R"))

mensaje_proceso("Iniciando exploración y estadística descriptiva")



kc_house_clean <- cargar_datos("kc_house_clean.csv", "processed")

# -----------------------------------------------------------------------------
# GRAFICO 1: COMPARACIÓN MEDIA Y MEDIANA POR WATERFRONT
# -----------------------------------------------------------------------------

mensaje_proceso("Generando gráfico de barras: Media vs Mediana por Vista al Mar")

mean_median_total_waterfront <- cargar_datos("mean_median_total_waterfront.csv" ,"processed")


data_waterfront_comparison <- mean_median_total_waterfront %>%

  pivot_longer(
    cols = c(precio_promedio, precio_mediano),
    names_to = "medida",
    values_to = "precio"
  ) %>%
  mutate(
    medida = factor(medida, levels = c("precio_promedio", "precio_mediano")),
    medida_label = case_when(
      medida == "precio_promedio" ~ "Media",
      medida == "precio_mediano" ~ "Mediana"
    )
  )

#  gráfico de barras CORREGIDO
plot_waterfront_comparison <- data_waterfront_comparison %>%
  ggplot(aes(x = waterfront, y = precio, fill = medida)) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7,
    color = "white"
  ) +
  
  geom_text(
    aes(label = scales::dollar(round(precio, 0))),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 3.5,
    fontface = "bold"
  ) +
 
  geom_text(
    aes(
      y = 0,
      label = paste("n =", scales::comma(n))
    ),
    position = position_dodge(width = 0.8),
    vjust = 2,
    size = 3,
    color = "gray40"
  ) +
  
  scale_fill_manual(
    name = "Medida",
    values = c(
      "precio_promedio" = colores_proyecto[["primario"]],     
      "precio_mediano" = colores_proyecto[["gris_claro"]]  
    ),
    labels = c("Media", "Mediana")
  ) +
  scale_y_continuous(
    labels = scales::dollar_format(),
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Ubicación frente a la costa como un idicador de lujo",
    subtitle = "El precio mediano de las viviendas con vistas al mar triplica a las viviendas que no la tienen",
    x = "Tipo de Vivienda",
    y = "Precio (USD)",
    caption = paste(
      "Total de viviendas:",
      scales::comma(nrow(kc_house_clean))
    )
  ) +
  tema_proyecto() +
  theme(
    legend.position = "top",
    axis.text.x = element_text(size = 11, face = "bold")
  )


guardar_grafico(plot_waterfront_comparison, "grafico_01_comparacion_media_mediana_waterfront")

mensaje_exito("Gráfico de comparación Media vs Mediana por Waterfront guardado")

print("Valores calculados:")
print(data_waterfront_comparison)


# -----------------------------------------------------------------------------
# GRAFICO 2: WATERFRONT POR GRADE 
# -----------------------------------------------------------------------------

mensaje_proceso("Generando gráfico de barras de Waterfront por Calidad (DESCENDENTE, Correcto).")
conteo_waterfront_grade_f <- cargar_datos("conteo_waterfront_grade_f.csv", "processed")

plot_grade_waterfront_freq <- conteo_waterfront_grade_f %>%
  ggplot(aes(x = fct_rev(fct_reorder(grade_f, N_waterfront, .desc = TRUE)), y = N_waterfront)) +
  
  geom_bar(stat = "identity", fill = colores_proyecto["primario"]) +
  geom_text(aes(label = N_waterfront), hjust = -0.5, size = 3.5) + 
  
  coord_flip() + 
  
  labs(
    title = "Las viviendas frente a la costa se construyen con buenos materiales",
    subtitle = "Viviendas de lujo: 19% de las viviendas con vista al mar son casas de diseño",
    x = "Categoría de Construcción (Grade)",
    y = "N° de Viviendas Waterfront"
  ) +
  tema_proyecto()

guardar_grafico(plot_grade_waterfront_freq, "grafico_02_waterfront_freq_grade")


# -----------------------------------------------------------------------------
# GRAFICO 3:  WATERFRONT por CONDITION 
# -----------------------------------------------------------------------------

mensaje_proceso("Generando gráfico de barras de Waterfront por Condición (DESCENDENTE, Correcto).")
conteo_waterfront_condition_f <- cargar_datos("conteo_waterfront_condition_f.csv", "processed")

plot_condition_waterfront_freq <- conteo_waterfront_condition_f %>%
  ggplot(aes(x = fct_rev(fct_reorder(condition_f, N_waterfront, .desc = TRUE)), y = N_waterfront)) +
  
  geom_bar(stat = "identity", fill = colores_proyecto["violeta_oscuro"]) +
  geom_text(aes(label = N_waterfront), hjust = -0.5, size = 3.5) +
  
  coord_flip() + 
  
  labs(
    title = "Estado actual de las viviendas frente a la costa",
    subtitle = "Las viviendas con vista al mar están en codiciones promedio o mejor",
    x = "Nivel de Condición",
    y = "N° de Viviendas Waterfront"
  ) +
  tema_proyecto()

guardar_grafico(plot_condition_waterfront_freq, "grafico_03_waterfront_freq_condition")


# =============================================================================
# GRAFICO 4: MEDIA Y MEDIANA DE PRECIO por REGIÓN
# =============================================================================
mensaje_proceso("Generando gráfico de barras agrupadas: Precio por Región.")
price_mean_region<- cargar_datos("price_mean_region.csv", "processed")

plot_data_price_region <- price_mean_region %>%
  dplyr::select(region, precio_promedio, precio_mediano) %>%
  pivot_longer(
    cols = c(precio_promedio, precio_mediano),
    names_to = "tipo_medida",
    values_to = "valor"
  ) %>%
  mutate(
    tipo_medida = factor(
      tipo_medida,
      levels = c("precio_promedio", "precio_mediano"),
      labels = c("Precio Promedio (Media)", "Precio Mediano (Mediana)")
    )
  )

plot_price_region_comparison <- plot_data_price_region %>%
  ggplot(aes(x = fct_reorder(region, valor, .fun = mean, .desc = TRUE), 
             y = valor, 
             fill = tipo_medida)) +
  
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
  
  geom_text(
    aes(label = scales::dollar_format(accuracy = 1)(valor)), 
    position = position_dodge(width = 0.8), 
    vjust = -0.5, 
    size = 3.5
  ) +
  
  # ASIGNACIÓN DE COLORES CORREGIDA - Ahora con el orden correcto
  scale_fill_manual(
    name = "Medida",
    values = c(
      "Precio Promedio (Media)" = colores_proyecto[["primario"]],     
      "Precio Mediano (Mediana)" = colores_proyecto[["gris_claro"]]   
    ),
    breaks = c("Precio Promedio (Media)", "Precio Mediano (Mediana)") 
  ) +
  
  scale_y_continuous(
    labels = scales::dollar_format(),
    expand = expansion(mult = c(0, 0.1))
  ) +
  
  labs(
    title = "Comparación del precio promedio y mediano por región geográfica",
    subtitle = "Las viviendas más grandes y más caras en promedio se encuentran en la Región Este",
    x = "Región Geográfica",
    y = "Valor (USD)",
    fill = "Medida"
  ) +
  
  tema_proyecto() +
  
  theme(
    legend.position = "top", 
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    legend.title = element_text(face = "bold")
  )

guardar_grafico(plot_price_region_comparison, "grafico_04_price_mean_median_by_region")

mensaje_exito("Gráfico de precios por región guardado exitosamente.")


# =============================================================================
# GRAFICO 5: MEDIA DEL TAMAÑO (SQFT) por REGIÓN
# =============================================================================

mensaje_proceso("Generando gráfico de barras para el tamaño promedio (SQFT) por Región.")
sqft_by_region <- cargar_datos("sqft_by_region.csv", "processed")


colores_region_barras <- c(
  "Seattle" = colores_proyecto[["verde"]],                  
  "South" = colores_proyecto[["azul_oscuro"]],    
  "North" = colores_proyecto[["secundario"]],  
  "East" = colores_proyecto[["terciario"]]    
)

plot_sqft_region_comparison <- sqft_by_region %>%
  ggplot(aes(x = fct_reorder(region, sqft_promedio, .desc = TRUE), 
             y = sqft_promedio,
             fill = region)) +  
  
  geom_bar(stat = "identity") +  
  
  geom_text(
    aes(label = scales::comma(round(sqft_promedio))), 
    vjust = -0.5, 
    size = 3.5
  ) +
  
  
  scale_fill_manual(
    values = colores_region_barras,
    guide = "none"  
  ) +
  
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.1))  
  ) +
  
  labs(
    title = "Tamaño promedio de viviendas (pies cuadrados) por Región",
    subtitle = "La región Este tiene en promedio las viviendas más grandes",
    x = "Región Geográfica",
    y = "Área Habitable Promedio (Pies Cuadrados)"
  ) +
  
  tema_proyecto() +
  
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

guardar_grafico(plot_sqft_region_comparison, "grafico_05_sqft_mean_by_region")

# -----------------------------------------------------------------------------
# GRAFICO 6: EVOLUCIÓN DE SQFT por REGIÓN 
# -----------------------------------------------------------------------------

mensaje_proceso("Generando gráfico de evolución histórica del tamaño promedio por Región.")

colores_region <- c(
  "Seattle" = colores_proyecto[["verde"]], 
  "South" = colores_proyecto[["azul_oscuro"]],  
  "North" = colores_proyecto[["secundario"]],  
  "East" = colores_proyecto[["terciario"]]     
)

evolucion_sqft_region <- kc_house_clean %>%
  filter(yr_built >= 1998 & yr_built <= 2015) %>%
  group_by(yr_built, region) %>%
  summarise(
    sqft_promedio = mean(sqft_living, na.rm = TRUE),
    n_casos = n(), 
    .groups = "drop"
  )

plot_sqft_evolution_region <- evolucion_sqft_region %>%
  ggplot(aes(x = yr_built, y = sqft_promedio, color = region)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(
    values = colores_region,
    name = "Región Geográfica"
  ) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0.05, 0.1))
  ) +
  scale_x_continuous(
    breaks = seq(1998, 2015, by = 2),  
    limits = c(1997.5, 2015.5),        
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  labs(
    title = "Evolución del tamaño promedio de viviendas por Región (1998-2015)", 
    subtitle = "La región Este experimenta un crecimiento significativo en el tamaño de sus viviendas.", 
    x = "Año de Construcción",
    y = "Área Habitable Promedio (Pies Cuadrados)",
    color = "Región Geográfica",
    caption = "Período: 1998-2015 | Fuente: King County Housing Data" 
  ) +
  tema_proyecto() +
  theme(
    legend.position = "top",
    legend.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
guardar_grafico(plot_sqft_evolution_region, "grafico_06_evolucion_sqft_por_region_final")


