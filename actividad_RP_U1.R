data <- read_excel("DATASET_RP_U1.xlsx")

# ------------------- PARTE 1: EXPLORACIÓN DE LOS DATOS -------------------
# Paso 1:  Explorar las variables, ver el tipo de dato y ciertos datos.
# Ver estructura general del dataset
str(data)

# Ver nombres de las columnas
names(data)

# Ver resumen estadístico de todas las variables
summary(data)

# Paso 2:  Ver las primeras 25 filas de la base de datos. Luego, mostrar las 9 últimas filas 
# Primeras 25 filas
head(data, 25)

# Últimas 9 filas
tail(data, 9)

# Paso 3: Columnas, nombre cliente, producto, total de crédito plazo, y cuotas canceladas
data_seleccion <- data %>%
  select(`Nombre Cliente`, Producto, `Total credito`, Plazo, `Cuotas canceladas`)

# Visualizar las primeras filas
head(data_seleccion, 10)

#Paso 4: Mostrar los créditos con cuotas canceladas iguales o mayores a 9
data_cuotas_altas <- data %>%
  filter(`Cuotas canceladas` >= 9)

# Mostrar los resultados
data_cuotas_altas

# ------------------- PARTE 2: Limpieza y transformación de los datos -------------------
#Paso 5: Ordenar la base de datos por total de crédito en orden descendente.
# Ordenar por Total crédito en orden descendente
data_ordenada <- data %>%
  arrange(desc(`Total credito`))

# Mostrar las primeras filas
head(data_ordenada, 10)

# PASO 6: reemplazar valores inusuales (>=8) por NA en una nueva columna 
# 1) Comprobar que 'Cuotas canceladas' sea numérica. Si no lo es, la convertimos.
#    Esto evita errores si la columna venía como character/factor.
if (!is.numeric(data$`Cuotas canceladas`)) {
  data <- data %>%
    mutate(`Cuotas canceladas` = as.numeric(as.character(`Cuotas canceladas`)))
  cat("Se intentó convertir 'Cuotas canceladas' a numérico. NAs producidos por la conversión:",
      sum(is.na(data$`Cuotas canceladas`)), "\n")
}

# 2) Crear la nueva columna: 'Cuotas_canceladas_NA' (NA real donde cuotas >= 8)
data_limpia <- data %>%
  mutate(Cuotas_canceladas_NA = ifelse(`Cuotas canceladas` >= 8, NA_real_, `Cuotas canceladas`))

# 3) Verificar los primeros registros y comparar original vs nueva columna
head(data_limpia %>% select(`Cuotas canceladas`, Cuotas_canceladas_NA), 20)

# 4) Contar cuántos valores fueron reemplazados (cuántos NA nuevos en la columna)
reemplazados <- sum(is.na(data_limpia$Cuotas_canceladas_NA))
cat("Cantidad de valores reemplazados por NA en 'Cuotas_canceladas_NA':", reemplazados, "\n")

#PASO 7: Crear la columna H_CREDITO 
data_limpia <- data_limpia %>%
  mutate(H_CREDITO = ifelse(`Cuotas canceladas` > 8, 
                            "crédito habilitado", 
                            "no habilitado cred"))

# Verificamos los primeros 20 valores para confirmar
head(data_limpia %>% select(`Cuotas canceladas`, H_CREDITO), 20)

# Contar cuántos casos hay de cada tipo
table(data_limpia$H_CREDITO)

#PASO 8: Estandarizar nombres de productos 

data_limpia <- data_limpia %>%
  mutate(Producto_Limpio = case_when(
    str_detect(tolower(Producto), "audif") ~ "Audifonos",
    str_detect(tolower(Producto), "estuf") ~ "Estufa",
    str_detect(tolower(Producto), "secad") | str_detect(tolower(Producto), "cecadora") ~ "Secadora",
    TRUE ~ Producto  # mantiene el nombre original si no coincide con los anteriores
  ))

# Verificamos algunos ejemplos de la nueva columna
data_limpia %>%
  select(Producto, Producto_Limpio) %>%
  distinct() %>%
  head(20)

write.xlsx(data_limpia, "DATASET_RP_U1_LIMPIO.xlsx")

#Parte 3: Visualización de los datos
# 9) Gráfico de barras comparando cuotas canceladas y pendientes
library(ggplot2)

# Convertir los datos a formato largo (para comparar fácilmente)
library(tidyr)

data_larga <- data_limpia %>%
  select(`Cuotas canceladas`, `Cuotas pendientes`) %>%
  pivot_longer(cols = c(`Cuotas canceladas`, `Cuotas pendientes`),
               names_to = "Tipo_Cuota",
               values_to = "Cantidad")

# Crear el gráfico
ggplot(data_larga, aes(x = Tipo_Cuota, y = Cantidad, fill = Tipo_Cuota)) +
  geom_bar(stat = "summary", fun = "mean") +
  labs(title = "Comparación de cuotas canceladas y pendientes",
       x = "Tipo de cuota",
       y = "Promedio de cuotas",
       fill = "Tipo de cuota") +
  theme_minimal()

#10) Cantidad de productos vendidos por marca
library(ggplot2)
library(dplyr)

# Contar cuántos productos se vendieron por marca
productos_por_marca <- data_limpia %>%
  group_by(Marca) %>%
  summarise(Cantidad = n()) %>%
  arrange(desc(Cantidad))

# Mostrar tabla resumida en la consola
print(productos_por_marca)

# Crear gráfico de barras
ggplot(productos_por_marca, aes(x = reorder(Marca, -Cantidad), y = Cantidad)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  labs(title = "Cantidad de productos vendidos por marca",
       x = "Marca",
       y = "Cantidad de productos vendidos") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
