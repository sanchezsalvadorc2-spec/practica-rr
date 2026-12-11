# 02_ml_imputacion.R: casos 19 al 23
# Examen Final - Sistematización y Métodos Estadísticos (UPSJB). Datos sintéticos.
set.seed(2026)
library(here)   # rutas relativas, p. ej. here("datos","imputacion.csv")
library(mice)
library(cluster)


# ---------- CASO 19 ----------
set.seed(2026)
vars <- c("edad","fuerza0")              # SOLO variables disponibles al ingreso
ids  <- unique(visitas$id)
id_tr <- sample(ids, round(0.7*length(ids)))   # se sortean PACIENTES, no filas
train <- visitas[visitas$id %in% id_tr, ]
test  <- visitas[!(visitas$id %in% id_tr), ]
# Estandarizar con parámetros aprendidos SOLO en entrenamiento
mu <- colMeans(train[,vars]); sdv <- apply(train[,vars], 2, sd)
Xtrain <- scale(train[,vars], center=mu, scale=sdv)
Xtest  <- scale(test[,vars],  center=mu, scale=sdv)
mod  <- glm(y ~ ., family=binomial,
            data=data.frame(Xtrain, y=train$recuperacion))
prob <- predict(mod, newdata=data.frame(Xtest), type="response")
pROC::auc(test$recuperacion, prob)       # AUC en prueba
table(Predicho=prob > 0.5, Real=test$recuperacion)

# ---------- CASO 20 ----------
X <- d[,c("fuerza","velocidad","levantarse","equilibrio")]
pca <- prcomp(X, center=TRUE, scale.=TRUE)
summary(pca)                                   # proporción y acumulada
cumsum(pca$sdev^2 / sum(pca$sdev^2))
screeplot(pca, type="lines")
pca$rotation                                   # cargas

# ---------- CASO 21 ----------
set.seed(2026)
Z  <- scale(X)
km3 <- kmeans(Z, centers=3, nstart=50)
km3$centers        # centroides estandarizados
km3$size
# Elegir k: codo y silueta
wss <- sapply(2:8, function(k) kmeans(Z, k, nstart=50)$tot.withinss)
plot(2:8, wss, type="b", xlab="k", ylab="Suma de cuadrados intra")
library(cluster)
mean(silhouette(km3$cluster, dist(Z))[,3])

# ---------- CASO 22 ----------
mi <- read.csv(here("datos","imputacion.csv"))
mean(is.na(mi$distancia6))                 # 0.15
mi$falta <- is.na(mi$distancia6)
t.test(dolor0 ~ falta, data=mi)            # la ausencia se relaciona con dolor0 (MAR)
md.pattern(mi, plot=FALSE)
 
pred <- make.predictorMatrix(mi)
pred[, "id"] <- 0; pred["id", ] <- 0       # id NO entra como predictor
pred[, "falta"] <- 0; pred["falta", ] <- 0 # indicador auxiliar fuera
imp <- mice(mi, m=20, predictorMatrix=pred, seed=2026, printFlag=FALSE)
plot(imp)                                  # convergencia
densityplot(imp, ~ distancia6)             # observados vs imputados

# ---------- CASO 23 ----------
ajustes  <- with(imp, lm(distancia6 ~ grupo + edad + dolor0 + distancia0 + sesiones))
resultado <- mice::pool(ajustes)
summary(resultado, conf.int=TRUE)
 
# Cálculo manual (reglas de Rubin)
Q <- c(2.0, 2.4, 2.2); U <- rep(0.16, 3); m <- 3
Qbar <- mean(Q)                       # 2.2
Ubar <- mean(U)                       # 0.16
B    <- sum((Q - Qbar)^2) / (m - 1)   # 0.04
Tt   <- Ubar + (1 + 1/m) * B          # 0.2133
sqrt(Tt)                              # 0.4619
