################################
#Clase 27/8
################################

# EJEMPLOS DE ESTADÍSTICA DESCRIPTIVA 

# --- Paquetes necesarios: Instalar solo la primera vez:

install.packages("corrplot")
install.packages("ggplot2")
install.packages("MASS")

library(corrplot)
library(ggplot2)
library(MASS)


# ===================================================
# CREACIÓN DE DATOS SIMPLES (sin distribuciones)
# ===================================================

# --- 1) 10 datos "manuales" para las variables X ^ Y


X <- c(2, 4, 3, 5, 6, 4, 7, 8, 5, 6)     
Y <- c(4, 5, 6, 7, 8, 6, 9, 10, 7, 8)    


######################################################
# Moda (función casera)
moda <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}
####################################################

#calcular media, mediana y moda 

mean(X)
mean(Y)
median(X)


#Calcular varianza y DS

var(X)
sd(Y)

##############################################################
#Escalar en datos (n)

set.seed(123) #semilla 

X <- sample(1:100, 1000, replace=TRUE)   # 1000 valores entre 1 y 100
Y <- X + sample(1:10, 1000, replace=TRUE) # Y parecido a X, con un poco más de variab.

mean (X)
median(X)


DATOS<-data.frame(X,Y)

cov(X,Y)
moda(X)


