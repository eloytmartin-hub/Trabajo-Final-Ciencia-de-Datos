# =============================================================================
# SCRIPT 06: TEST DE HIPÓTESIS Y REGRESIÓN MÚLTIPLE (H1)
# =============================================================================

# Cargar dependencias
source(here::here("config", "parametros.R"))
source(here::here("functions", "carga_funciones.R"))
source(here::here("functions", "visualizacion_funciones.R")) 
source(here::here("functions", "limpieza_funciones.R"))

mensaje_proceso("Iniciando análisis de regresión y test de Hipótesis 1")

# -----------------------------------------------------------------------------
# CARGA DEL DATASET PROCESADO 
# -----------------------------------------------------------------------------

mensaje_proceso("Cargando el dataset limpio y transformado")

kc_house_inferencia <- cargar_datos("kc_house_inferencia.csv", "processed")


# -----------------------------------------------------------------------------
# 1. VERIFICACIÓN DE SUPUESTOS
# -----------------------------------------------------------------------------

# Normalidad


# N = 21596 , por TCL se garantiza la normalidad de la media muestral 

# Homogeneidad de las varianzas

# test de Levene
library(car)
levene_result <- car::leveneTest(price ~ as.factor(waterfront), data = kc_house_inferencia) 

print(levene_result)

#rechazamos H0, las varianzas son diferentes, debemos usar la correción de Welch para el test
# R lo usa por defecto en el test.


# -----------------------------------------------------------------------------
# 2. TEST DE HIPÓTESIS (T-TEST): VARIABLE WATERFRONT.
# -----------------------------------------------------------------------------
mensaje_proceso("Realizando test de diferencia de medias entre Waterfront (1) y No-Waterfront (0).")

t.test(price ~ waterfront,
       data = kc_house_inferencia)


# t-empírico: -12.875
# t-crítico: 1.975
# como el el modulo del t-empírico es mayor al crítico se rechaza H0 ->
# -> Conclusión: Hemos encontrado evidencia muestral de que el precio promedio de las viviendas con vista al mar es estadísticamnte diferente al precio promedio de las viviendas sin vista al mar

# otra forma de verlo es que el p-value es extremadamente bajo, el p-value es la probabilidad de cometer el error de tipo 1
# es decir de rechazar H0 cuando es cierto.


# -----------------------------------------------------------------------------
# GRAFICO 15: TEST DE HIPÓTESIS
# -----------------------------------------------------------------------------

mensaje_proceso("Generando gráfico de distribución T con regiones de rechazo.")

# 1. Definir los parámetros del test
df_t <- 162.23 
t_empirico <- -12.875 
# Calcular el valor crítico (para alfa = 0.05)
t_critico_abs <- qt(0.975, df = df_t) 

# 2. Crear datos para la curva de la distribución t (Rango visible: -5 a +5)
curva_t <- data.frame(t_valor = seq(-5, 5, length.out = 500)) %>%
  mutate(densidad = dt(t_valor, df = df_t)) 

# 3. Crear datos para las regiones de rechazo (shading)
region_rechazo_izquierda <- curva_t %>%
  filter(t_valor <= -t_critico_abs)
region_rechazo_derecha <- curva_t %>%
  filter(t_valor >= t_critico_abs)

# 4. Generar el gráfico
plot_t_test_final <- ggplot(curva_t, aes(x = t_valor, y = densidad)) +
  
  # A. Dibujar las zonas de rechazo (áreas sombreadas)
  geom_area(data = region_rechazo_izquierda, fill = colores_proyecto["secundario"], alpha = 0.4) +
  geom_area(data = region_rechazo_derecha, fill = colores_proyecto["secundario"], alpha = 0.4) +
  
  # B. Dibujar la curva principal (Zona de no rechazo)
  geom_line(color = colores_proyecto["gris_oscuro"], linewidth = 1) +
  
  # C. Líneas del Valor Crítico
  geom_vline(xintercept = c(-t_critico_abs, t_critico_abs), 
             linetype = "dashed", color = colores_proyecto["gris_oscuro"], linewidth = 0.8) +
  
  # D. Línea del Valor Empírico (T_emp): Resaltada
  # Su valor (-12.876) queda fuera del rango visible, demostrando la significancia.
  geom_vline(xintercept = t_empirico, 
             color = colores_proyecto["primario"], 
             linewidth = 1, linetype = "solid") +
  
  # E. Etiqueta para T_emp (Fuera de Escala)
  annotate("text", x = min(curva_t$t_valor) + 0.1, y = max(curva_t$densidad) * 0.9, 
           label = paste0("T Empírico: ", round(t_empirico, 2), "\n(En zona de rechazo extrema)"),
           hjust = 0, size = 4, color = colores_proyecto["primario"]) +
  
  # F. Etiquetas para T_crit
  annotate("text", x = t_critico_abs + 0.6, y = dt(t_critico_abs, df_t)/2, size = 3.5, 
           label = paste0("T Crítico: ", round(t_critico_abs, 3)), color = colores_proyecto["gris_oscuro"]) +
  
  labs(
    title = "Visualización del T-Test: Diferencia de Precios por Waterfront",
    subtitle = "Se rechaza H0 dado que el t empírico (-12.88) cae mucho más allá de la zona de no rechazo (\u00B11.97).",
    x = "Valor T",
    y = "Densidad de Probabilidad"
  ) +
  tema_proyecto() +
  theme(
    panel.grid.major.y = element_blank(),
    axis.line = element_line(color = "black") 
  )

guardar_grafico(plot_t_test_final, "grafico_15_distribucion_t_test_final")

mensaje_exito("Gráfico de la Distribución T con zonas de rechazo guardado.")



# -----------------------------------------------------------------------------
# 2. VARIABLES CATEGÓRICAS
# -----------------------------------------------------------------------------

kc_house_inferencia <- kc_house_inferencia %>%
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
)

kc_house_inferencia <- kc_house_inferencia %>%
  mutate(
    calidad = case_when(
      condition == 1 ~ 'Poor- Worn out',
      condition == 2 ~ 'Fair- Badly worn',
      condition == 3 ~ 'Average',
      condition == 4 ~ 'Good',
      condition == 5 ~ 'Very Good',
      TRUE ~ 'Unknown'
    ),
    condition_f = factor(
      calidad)
  )

kc_house_inferencia <- kc_house_inferencia %>%
  mutate(
    # Creando todas las dummy para calidad
    calidad = case_when(
      condition == 1 ~ 'Poor- Worn out',
      condition == 2 ~ 'Fair- Badly worn',
      condition == 3 ~ 'Average',
      condition == 4 ~ 'Good',
      condition == 5 ~ 'Very Good',
      TRUE ~ 'Unknown'
    ),
    condition_f = factor(
      calidad)
  )

kc_house_inferencia <- kc_house_inferencia %>%
  mutate(
    # asegurando que la variable región sea una dummy
    ubicacion = case_when(
      region_num == 1 ~ 'East',
      region_num == 2 ~ 'North',
      region_num == 3 ~ 'Seattle',
      region_num == 4 ~ 'South',
      TRUE ~ 'Unknown'
    ),
    region_f = factor(
      ubicacion)
  )

kc_house_inferencia <- kc_house_inferencia %>%
  mutate(
    waterfront = as.factor(waterfront)
  )

class(kc_house_inferencia$zipcode)
class(kc_house_inferencia$condition_f)


# -----------------------------------------------------------------------------
# 3. VERIFICACIÓN SUPUESTOS DE MCO
# -----------------------------------------------------------------------------

modelo_waterfront <- lm(log(price) ~ waterfront + sqft_living + bedrooms + bathrooms + condition_f + grade_f + age + renovated + region_f ,data = kc_house_inferencia)
summary(modelo_waterfront)

# Multicolinealidad

# Seleccionar variables numéricas
vars_numericas <- kc_house_inferencia %>% select(price, sqft_living, bedrooms, bathrooms, age)
# Matriz de correlación
cor(vars_numericas) %>% round(3)

# Calcular VIF
mensaje_proceso("Verificación de Multicolinealidad (VIF)")

vif(modelo_waterfront)


# Heterocedasticidad

mensaje_proceso("Generando Gráfico de Residuos vs. Valores Ajustados (Prueba Visual de Homocedasticidad).")

# El gráfico 1 del diagnóstico de lm()
# plot(modelo_waterfront, 1)

# Test de Breusch-Pagan
bptest(modelo_waterfront)

# test de white (codigo que funciona)
bptest(modelo_waterfront, ~ waterfront + sqft_living + bedrooms + bathrooms + condition_f + grade_f + age + renovated + region_f + 
         I(sqft_living^2) + I(bedrooms^2) + I(bathrooms^2) + I(age^2), data = kc_house_inferencia)

# el test de white -> encontramos evidencia muestral de heterocedasticidad, las varianzas del termino de error no son constantes para todas las observaciones
# aplicar errores robustos de white

# -----------------------------------------------------------------------------
# 3. REGRESIÓN LINEAL MÚLTIPLE - ERRORES ROBUSTOS DE WHITE
# -----------------------------------------------------------------------------


# sin los errores robustosde White
modelo_waterfront <- lm(log(price) ~ waterfront + sqft_living + bedrooms + bathrooms + condition_f + grade_f + age + renovated + region_f ,data = kc_house_inferencia)
summary(modelo_waterfront)

# con los errores robustos de White
coeftest(modelo_waterfront, vcov = vcovHC(modelo_waterfront, type = "HC1"))



# -----------------------------------------------------------------------------
# GRAFICO 16: VISUALIZACIÓN DE LA MATRIZ DE CORRELACIÓN (Heatmap)
# -----------------------------------------------------------------------------

mensaje_proceso("Generando Heatmap de Correlación para variables continuas.")

# 1. CÁLCULO Y TRANSFORMACIÓN (Matriz a Formato Largo)
# Se asume que vars_numericas ya fue creado en la sección anterior
vars_numericas <- kc_house_inferencia %>% 
  dplyr::select(price, sqft_living, bedrooms, bathrooms, age) %>%
  mutate(bedrooms = as.numeric(bedrooms), bathrooms = as.numeric(bathrooms))

matriz_correlacion <- cor(vars_numericas, use = "pairwise.complete.obs")

# Se requiere 'tibble::rownames_to_column' y 'tidyr::pivot_longer' (parte del tidyverse)
matriz_cor_tidy <- matriz_correlacion %>%
  as.data.frame() %>%
  rownames_to_column("variable1") %>% 
  tidyr::pivot_longer(-variable1, names_to = "variable2", values_to = "correlacion")

# 2. VISUALIZACIÓN
plot_correlacion <- matriz_cor_tidy %>%
  ggplot(aes(x = variable1, y = variable2, fill = correlacion)) +
  
  
  geom_tile(color = "white") +
  
  geom_text(aes(label = round(correlacion, 2)), color = "black", size = 4) +
  
  scale_fill_gradient2(low = colores_proyecto["secundario"], high = colores_proyecto["primario"], 
                       mid = "white", midpoint = 0, limit = c(-1, 1)) +
  
  labs(title = "Matriz de Correlación",
       subtitle = "Relaciones entre el precio y las variables predictoras continuas.",
       x = "", y = "", fill = "Correlación") +
  tema_proyecto() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

guardar_grafico(plot_correlacion, "grafico_16_matriz_correlacion_heatmap")







