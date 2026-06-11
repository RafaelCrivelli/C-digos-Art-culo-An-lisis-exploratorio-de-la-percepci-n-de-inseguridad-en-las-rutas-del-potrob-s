library(readxl)
library(psych)
library(polycor)
library(GPArotation)
library(lavaan)
library(semTools)
library(corrplot)

datos <- read_excel("C:/Users/rafae/Downloads/bd dimensiones.xlsx")


modelo_reducido <- datos[, c(
  
  "PM1","PM2","PM4","PM5","PM6",
  
  "VD1","VD2","VD3","VD4"
  
)]
modelo_reducido <- data.frame(
  lapply(modelo_reducido, as.numeric)
)
for(i in names(modelo_reducido)){
  
  modelo_reducido[[i]] <-
    as.numeric(factor(modelo_reducido[[i]]))
}

#mtz policorica
cor_reducido <- polychoric(modelo_reducido, correct=0)

matriz_reducido <- cor_reducido$rho

round(matriz_reducido, 2)

corrplot(matriz_reducido)

kmo_reducido <- KMO(matriz_reducido)

kmo_reducido
bartlett_reducido <- cortest.bartlett(
  
  matriz_reducido,
  
  n = nrow(modelo_reducido)
  
)

bartlett_reducido

###

fa.parallel(
  
  matriz_reducido,
  
  n.obs = nrow(modelo_reducido),
  
  fa = "fa"
  
)

#AFE

afe_reducido <- fa(
  
  matriz_reducido,
  
  nfactors = 3,
  
  rotate = "oblimin",
  
  fm = "minres"
)
print(afe_reducido)

print(
  
  afe_reducido$loadings,
  
  cutoff = 0.30
  
)


afe_reducido$communality


afe_reducido$Vaccounted

##OmegaMacdonald

omega_reducido <- omega(
  
  matriz_reducido,
  
  n.obs = nrow(modelo_reducido)
  
)

omega_reducido


#alpha ord
matriz_reducido <- as.matrix(matriz_reducido)  

alpha_ordinal_reducido <- psych::alpha(
  
  x = matriz_reducido,
  
  n.obs = nrow(modelo_reducido),
  
  check.keys = FALSE
  
)

alpha_ordinal_reducido$total
alpha_ordinal_reducido$item.stats


#### alpha crombach

alpha_clasico_reducido <- alpha(
  
  modelo_reducido
  
)

alpha_clasico_reducido$total



