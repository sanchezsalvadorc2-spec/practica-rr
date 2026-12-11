# 01_inferencia.R: casos 1 al 15
# Examen Final - Sistematización y Métodos Estadísticos (UPSJB). Datos sintéticos.
set.seed(2026)
library(here)   # rutas relativas, p. ej. here("datos","imputacion.csv")
library(emmeans)

# Base principal (la entrega el docente). Si no la tienes, el informe ya trae todas las cifras.
ruta <- here("datos","rehabilitacion.csv")
if (file.exists(ruta)) {
  d <- read.csv(ruta, stringsAsFactors=TRUE)
  d$cambio <- d$distancia6 - d$distancia0
}


# ---------- CASO 1 ----------
m1 <- lm(distancia6 ~ sesiones, data=d)
summary(m1)      # intercepto, pendiente, p, R^2
confint(m1)      # IC 95 % de la pendiente
coef(m1)[1] + coef(m1)[2]*12     # (b) predicción a 12 sesiones
predict(m1, data.frame(sesiones=12), interval="confidence")
range(d$sesiones)                # (d) 6-18: 30 sesiones sería extrapolar
par(mfrow=c(2,2)); plot(m1); par(mfrow=c(1,1))   # diagnósticos
shapiro.test(residuals(m1))
car::ncvTest(m1)                 # homocedasticidad

# ---------- CASO 2 ----------
plot(d$fuerza, d$velocidad)                 # linealidad / atípicos
cor.test(d$fuerza, d$velocidad, method="pearson")
cor(d$fuerza, d$velocidad)^2                  # r^2 (varianza compartida)
shapiro.test(d$fuerza); shapiro.test(d$velocidad)

# ---------- CASO 3 ----------
t.test(d$distancia6, d$distancia0, paired=TRUE)
dif <- d$distancia6 - d$distancia0
hist(dif); qqnorm(dif); qqline(dif)
shapiro.test(dif)                             # normalidad de las DIFERENCIAS

# ---------- CASO 4 ----------
levels(d$intensidad)            # Moderada primero => resta Moderada - Alta
t.test(cambio ~ intensidad, data=d, var.equal=FALSE)
tapply(d$cambio, d$intensidad, mean)
boxplot(cambio ~ intensidad, data=d)

# ---------- CASO 5 ----------
a1 <- aov(cambio ~ grupo, data=d)
summary(a1)
TukeyHSD(a1)
# Supuestos y alternativas
shapiro.test(residuals(a1))
car::leveneTest(cambio ~ grupo, data=d)
oneway.test(cambio ~ grupo, data=d, var.equal=FALSE)   # ANOVA de Welch
pairwise.t.test(d$cambio, d$grupo, pool.sd=FALSE, p.adjust.method="holm")
kruskal.test(cambio ~ grupo, data=d)

# ---------- CASO 6 ----------
a2 <- aov(cambio ~ grupo * intensidad, data=d)   # = grupo + intensidad + grupo:intensidad
summary(a2)
with(d, interaction.plot(grupo, intensidad, cambio))
# Efectos simples con ajuste de multiplicidad
emm <- emmeans(a2, ~ intensidad | grupo)
pairs(emm, adjust="tukey")                         # Alta vs Moderada dentro de cada programa
pairs(emmeans(a2, ~ grupo | intensidad), adjust="tukey")

# ---------- CASO 7 ----------
m0 <- lm(distancia6 ~ sesiones, data=d)
mA <- lm(distancia6 ~ sesiones + edad + distancia0, data=d)
mB <- lm(cbind(distancia6, fuerza) ~ sesiones + edad, data=d)
coef(m0)["sesiones"]; coef(mA)["sesiones"]; confint(mA)["sesiones",]
summary(mA)
summary(mB)            # un resumen por cada respuesta
car::Anova(mB)         # prueba multivariada (Pillai)

# ---------- CASO 9 ----------
mb <- glm(recuperacion ~ grupo + edad + dolor0, family=binomial, data=d)
summary(mb)
exp(cbind(OR=coef(mb), confint(mb)))    # OR e IC 95 %
nuevo <- data.frame(grupo="Combinado", edad=60, dolor0=6)
predict(mb, newdata=nuevo, type="response")   # probabilidad
predict(mb, newdata=nuevo, type="link")       # log-odds

# ---------- CASO 10 ----------
d$limitacion <- ordered(d$limitacion, levels=c("Alta","Moderada","Baja"))
mo <- MASS::polr(limitacion ~ grupo + edad, data=d, method="logistic", Hess=TRUE)
ct <- coef(summary(mo))
p  <- 2*pnorm(abs(ct[,"t value"]), lower.tail=FALSE)   # p aproximados
cbind(ct, p)
exp(coef(mo))                  # exp(beta) = 3,85 para Combinado
brant::brant(mo)               # supuesto de odds proporcionales

# ---------- CASO 11 ----------
mp <- glm(caidas ~ grupo + edad + offset(log(meses)),
          family=poisson(link="log"), data=d)
summary(mp)
exp(cbind(RR=coef(mp), confint(mp)))               # razón de tasas e IC
(1 - exp(coef(mp)["grupoCombinado"])) * 100        # % de reducción

# ---------- CASO 12 ----------
tab <- matrix(c(36,24,24,36), nrow=2, byrow=TRUE,
              dimnames=list(Programa=c("Supervisado","Domiciliario"),
                            Resultado=c("Recupera","No recupera")))
res <- chisq.test(tab, correct=FALSE)
res
res$expected          # esperados (todos = 30)
fisher.test(tab)      # alternativa si hubiera esperados < 5

# ---------- CASO 13 ----------
disp <- sum(residuals(mp, type="pearson")^2) / df.residual(mp)
disp                                  # ~1 = compatible con Poisson
# Si disp es claramente > 1:
mnb <- MASS::glm.nb(caidas ~ grupo + edad + offset(log(meses)), data=d)
mqp <- glm(caidas ~ grupo + edad + offset(log(meses)),
           family=quasipoisson, data=d)
summary(mnb); summary(mqp)

# ---------- CASO 14 ----------
cor.test(rangos$dolor, rangos$adherencia, method="spearman", exact=FALSE)

# ---------- CASO 15 ----------
cor.test(rangos$evaluador_a, rangos$evaluador_b, method="kendall", exact=FALSE)
# Para ACUERDO (no solo asociación): kappa ponderado
# irr::kappa2(rangos[,c("evaluador_a","evaluador_b")], weight="squared")
