# ===========================================================
# AED
#PROBABILIDAD Y ESTADISTICA EN CS DE DATOS
#UNdeC
# Actividad Práctica
# ===========================================================


#instalacion de paquetes necesarios (solo una vez)

#install.packages("data.table")
#install.packages("dplyr")
#install.packages("ggplot2")

#librerias (siempre)

library(data.table)
library(dplyr)
library(ggplot2)

#si olvidamos en donde estamos trabajando, o en donde el está el project, es importante utilizar: 

#getwd()   # muestra el directorio actual del proyecto
#list.files()  # lista todos los archivos ahí



# 1) Levantar la base (importar datos desde la carpeta en donde está alojado el project huésped)
datos <- fread("mercado_capitales.txt",
               sep = "\t", header = TRUE, na.strings = c("NA", ""))



cat("Dimensiones:", nrow(datos), "x", ncol(datos), "\n")
names(datos)


# ---- 2) Exploración CRUDA: Etapa inicial ----

# NAs por variable (valores faltantes)
colSums(is.na(datos))

# Porcentaje de NAs
round(colMeans(is.na(datos)) * 100, 2)

# Outliers marcados con flags
colSums(select(datos, starts_with("flag_out")))



# Estadísticos básicos (con NA y outliers incluidos)

summary (datos)
summary(datos[, .(ret_diario, beta_mercado, prima_riesgo)])

#Analisis grafico 


# Histogramas en "crudos": inicio

ggplot(datos[sample(.N, 800000)], aes(x = ret_diario)) +
  geom_histogram(bins = 100, fill = "steelblue") +
  labs(title = "ret_diario (base cruda)", x = "ret_diario")



ggplot(datos[!is.na(beta_mercado)][sample(.N, 800000)], aes(x = beta_mercado)) +
  geom_histogram(bins = 100, fill = "darkgreen") +
  labs(title = "beta_mercado (base cruda)", x = "beta_mercado")



ggplot(datos[sample(.N, 200000)], aes(x = prima_riesgo)) +
  geom_histogram(bins = 100, fill = "purple") +
  labs(title = "prima_riesgo (base cruda)", x = "prima_riesgo")



# Boxplots para visualizar outliers
ggplot(datos[sample(.N, 200000)], aes(y = ret_diario)) +
  geom_boxplot(outlier.alpha = 0.3, fill = "tomato") +
  labs(title = "ret_diario (con outliers)")



ggplot(datos[!is.na(beta_mercado)][sample(.N, 100000)], aes(y = beta_mercado)) +
  geom_boxplot(outlier.alpha = 0.3, fill = "orange") +
  labs(title = "beta_mercado (con outliers)")



ggplot(datos[sample(.N, 100000)], aes(y = prima_riesgo)) +
  geom_boxplot(outlier.alpha = 0.3, fill = "brown") +
  labs(title = "prima_riesgo (con outliers)")


# ---- 3) DEPURACIÓN: filtramos los NA y quitamos outliers ----

datos_limpios <- datos %>%
  filter(!is.na(beta_mercado)) %>%       # sacar NA de beta
  filter(flag_out_ret == FALSE,
         flag_out_beta == FALSE,
         flag_out_pr == FALSE)           # sacar outliers

cat("Dimensiones después de limpieza:", nrow(datos_limpios), "\n")

# Estadísticos básicos LIMPIOS
summary(datos_limpios[, c("ret_diario", "beta_mercado", "prima_riesgo")])

# Histogramas limpios
ggplot(datos_limpios[sample(nrow(datos_limpios), 200000), ], aes(x = ret_diario)) +
  geom_histogram(bins = 100, fill = "steelblue") +
  labs(title = "ret_diario (limpio)", x = "ret_diario")

ggplot(datos_limpios[sample(nrow(datos_limpios), 200000), ], aes(x = beta_mercado)) +
  geom_histogram(bins = 100, fill = "darkgreen") +
  labs(title = "beta_mercado (limpio)", x = "beta_mercado")

ggplot(datos_limpios[sample(nrow(datos_limpios), 200000), ], aes(x = prima_riesgo)) +
  geom_histogram(bins = 100, fill = "purple") +
  labs(title = "prima_riesgo (limpio)", x = "prima_riesgo")


