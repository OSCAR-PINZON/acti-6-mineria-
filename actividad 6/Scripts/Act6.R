
# BLOQUE 1 - Lectura de datos y preparación inicial
# ----------------------------------------------------------------
# Requisitos: coloca DATASET_RP_3.xlsx dentro de la carpeta "Datos"
# ----------------------------------------------------------------
if(!require(readxl)) install.packages("readxl", repos="https://cloud.r-project.org")
if(!require(tidyverse)) install.packages("tidyverse", repos="https://cloud.r-project.org")
if(!require(arules)) install.packages("arules", repos="https://cloud.r-project.org")
if(!require(arulesViz)) install.packages("arulesViz", repos="https://cloud.r-project.org")

library(readxl)
library(tidyverse)
library(arules)
library(arulesViz)

# Crear carpeta de resultados si no existe
if(!dir.exists("Resultados")) dir.create("Resultados")

# Leer el archivo Excel (ajusta la ruta si la has guardado en otro lugar)
ruta_archivo <- "Datos/DATASET_RP_3.xlsx"
df_raw <- read_excel(ruta_archivo)

# Mostrar nombres de columnas y las primeras filas para inspección
cat("Nombres de columnas detectadas:\n")
print(names(df_raw))
cat("\nPrimeras 6 filas (raw):\n")
print(head(df_raw))



# 2. Separar id_compra e item, eliminar columnas basura y limpiar datos
df <- df_raw %>%
  separate(`id_compra,item`, into = c("id_compra", "item"), sep = ",", extra = "merge") %>%
  select(id_compra, item) %>%           # nos quedamos solo con columnas útiles
  filter(!is.na(item), item != "")      # quitamos items vacíos

# Filtrar compras canceladas (las que comienzan con "C")
df <- df %>%
  filter(!str_starts(id_compra, "C"))

cat("\nPrimeras filas luego de limpieza:\n")
print(head(df))

# Contar cuántas filas quedaron
cat("\nTotal de registros después de limpiar canceladas y NAs:", nrow(df), "\n")




# 3. Calcular tamaño de cada transacción (número de productos por id_compra)
tam_transaccion <- df %>%
  group_by(id_compra) %>%
  summarise(tamano = n()) %>%
  arrange(desc(tamano))

cat("\nTamaño de transacciones (primeras filas):\n")
print(head(tam_transaccion))


# 4. Convertir df a formato de transacciones (library arules)
df_lista <- split(df$item, df$id_compra)

transacciones <- as(df_lista, "transactions")

cat("\nResumen de transacciones:\n")
print(summary(transacciones))



# 5. Itemsets individuales (1 ítem) ordenados por soporte
itemsets_1 <- eclat(
  transacciones,
  parameter = list(supp = 0.001, maxlen = 1)  # soporte mínimo muy bajo
)

# Ordenar de mayor a menor soporte
itemsets_1_sorted <- sort(itemsets_1, by = "support", decreasing = TRUE)

cat("\n=== TOP 20 Ítems individuales por soporte ===\n")
inspect(head(itemsets_1_sorted, 20))





# 7. ITEMSETS FRECUENTES DE MÁS DE 1 ÍTEM (PARES)
# ------------------------------------------------------------

itemsets_2 <- eclat(
  transacciones,
  parameter = list(
    supp = 0.001,
    minlen = 2,
    maxlen = 2    # 🔥 limite de tamaño del itemset para evitar desbordar memoria
  )
)

itemsets_2_sorted <- sort(itemsets_2, by = "support", decreasing = TRUE)

cat("\n=== TOP 20 Itemsets frecuentes (pares de ítems) ===\n")
inspect(head(itemsets_2_sorted, 20))


# ------------------------------------------------------------
# 8. CREACIÓN DE REGLAS DE ASOCIACIÓN (AJUSTADO)
# ------------------------------------------------------------

library(arules)

reglas <- apriori(
  transacciones,
  parameter = list(
    supp = 0.003,   # soporte mínimo ajustado
    conf = 0.7,     # confianza mínima 70%
    minlen = 2,     # mínimo 2 ítems
    maxlen = 3      # 🔥 límite para que no se cuelgue
  )
)

cat("\nResumen de reglas generadas:\n")
summary(reglas)

# Ordenar reglas por confianza
reglas_sorted <- sort(reglas, by = "confidence", decreasing = TRUE)

cat("\n=== TOP 20 Reglas con mayor confianza ===\n")
inspect(head(reglas_sorted, 20))





