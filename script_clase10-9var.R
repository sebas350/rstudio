# ===========================================================
# Medias avanzadas, varianza, desvío estándar, covarianza y correlación
# Se hace con base cruda y luego con base depurada
# ===========================================================
#install.packages("data.table")
#install.packages("dplyr")

  library(data.table)
  library(dplyr)
  library(ggplot2)
  library(reshape2)  # para pasar matriz a formato largo



########################################################################################
options(scipen = 999)
########################################################################################


# 1) Levantar la base
datos <- fread("mercado_capitales.txt",
               sep = "\t", header = TRUE, na.strings = c("NA",""))

# 2) varianzas y desvios

# ret_diario
cat("\nret_diario:\n")
cat("  Varianza =", var(datos$ret_diario, na.rm = TRUE), "\n")
cat("  Desvío   =", sd(datos$ret_diario,  na.rm = TRUE), "\n")

# beta_mercado
cat("\nbeta_mercado:\n")
cat("  Varianza =", var(datos$beta_mercado, na.rm = TRUE), "\n")
cat("  Desvío   =", sd(datos$beta_mercado,  na.rm = TRUE), "\n")

# prima_riesgo
cat("\nprima_riesgo:\n")
cat("  Varianza =", var(datos$prima_riesgo, na.rm = TRUE), "\n")
cat("  Desvío   =", sd(datos$prima_riesgo,  na.rm = TRUE), "\n")

# Covarianza y correlación (con casos completos)
cat("\nMatriz de Covarianza (cruda):\n")
print(cov(datos[, .(ret_diario, beta_mercado, prima_riesgo)], use = "complete.obs"))

cat("\nMatriz de Correlación (cruda):\n")
print(cor(datos[, .(ret_diario, beta_mercado, prima_riesgo)], use = "complete.obs"))

# 3) BASE DEPURADA ----------------------------
datos_limpios <- subset(
  datos,
  !is.na(beta_mercado) & !flag_out_ret & !flag_out_beta & !flag_out_pr
)

cat("\n=== BASE DEPURADA ===\n")

# ret_diario
cat("\nret_diario:\n")
cat("  Varianza =", var(datos_limpios$ret_diario, na.rm = TRUE), "\n")
cat("  Desvío   =", sd(datos_limpios$ret_diario,  na.rm = TRUE), "\n")

# beta_mercado
cat("\nbeta_mercado:\n")
cat("  Varianza =", var(datos_limpios$beta_mercado, na.rm = TRUE), "\n")
cat("  Desvío   =", sd(datos_limpios$beta_mercado,  na.rm = TRUE), "\n")

# prima_riesgo
cat("\nprima_riesgo:\n")
cat("  Varianza =", var(datos_limpios$prima_riesgo, na.rm = TRUE), "\n")
cat("  Desvío   =", sd(datos_limpios$prima_riesgo,  na.rm = TRUE), "\n")

# Covarianza y correlación (con casos completos)
cat("\nMatriz de Covarianza (depurada):\n")
print(cov(datos_limpios[, .(ret_diario, beta_mercado, prima_riesgo)], use = "complete.obs"))

cat("\nMatriz de Correlación (depurada):\n")
print(cor(datos_limpios[, .(ret_diario, beta_mercado, prima_riesgo)], use = "complete.obs"))


##########################################################################################


# Matriz de correlación (usando solo las 3 variables)
corr_cruda <- cor(datos[, .(ret_diario, beta_mercado, prima_riesgo)],
                  use = "complete.obs")

# Pasar a formato largo
melt_cruda <- melt(corr_cruda)

# Heatmap
ggplot(melt_cruda, aes(Var1, Var2, fill = value)) +
  geom_tile() +
  scale_fill_gradient2(low = "red", high = "blue", mid = "white",
                       midpoint = 0, limit = c(-1,1)) +
  labs(title = "Heatmap de Correlación - Base Cruda",
       x = "", y = "") +
  theme_minimal()
