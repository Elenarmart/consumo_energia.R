# ---------------------------------
# PROYECTO: Consumo energético
# ---------------------------------

# Paso 1: Crear vectores

energia <- c(rep("Renovable", 10), rep("No renovable", 10))

consumo <- c(50, 60, NA, 55, 70, 65, NA, 80, 75, 60,
             90, NA, 100, 95, 110, 105, NA, 120, 115, 100)

costo_kwh <- c(rep(0.12, 10), rep(0.20, 10))

# Paso 2: Limpieza de datos (reemplazar NA por mediana por grupo)

for (tipo in unique(energia)) {
  idx <- energia == tipo
  mediana <- median(consumo[idx], na.rm = TRUE)
  consumo[idx][is.na(consumo[idx])] <- mediana
}

# Paso 3: Crear dataframe

df_consumo <- data.frame(
  energia = energia,
  consumo = consumo,
  costo_kwh = costo_kwh
)

# Paso 4: Cálculos

# Costo total diario
df_consumo$costo_total <- df_consumo$consumo * df_consumo$costo_kwh

# Total consumo por tipo de energía
total_consumo <- tapply(df_consumo$consumo, df_consumo$energia, sum)

# Costo total por tipo de energía
total_costo <- tapply(df_consumo$costo_total, df_consumo$energia, sum)

# Media de consumo por tipo de energía
media_consumo <- tapply(df_consumo$consumo, df_consumo$energia, mean)

# Nueva columna ganancia (incremento 10%)
df_consumo$ganancia <- df_consumo$costo_total * 1.1

# Paso 5: Resumen

# Ordenar por costo_total descendente
df_ordenado <- df_consumo[order(df_consumo$costo_total, decreasing = TRUE), ]

# Top 3 costos
top_3_costos <- head(df_ordenado, 3)

# Lista final
resumen_energia <- list(
  dataframe_ordenado = df_ordenado,
  total_consumo = total_consumo,
  total_costo = total_costo,
  top_3_costos = top_3_costos
)

# Mostrar resultado
print(resumen_energia)
