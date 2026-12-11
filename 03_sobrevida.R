# 03_sobrevida.R: casos 16 al 18
# Examen Final - Sistematización y Métodos Estadísticos (UPSJB). Datos sintéticos.
set.seed(2026)
library(here)   # rutas relativas, p. ej. here("datos","imputacion.csv")
library(survival)

# Base principal (la entrega el docente); el caso 16 funciona sin ella
ruta <- here("datos","rehabilitacion.csv")
if (file.exists(ruta)) d <- read.csv(ruta, stringsAsFactors=TRUE)


# ---------- CASO 16 ----------
mini <- data.frame(dias=c(2,4,5,7,8,10), evento=c(1,0,1,1,0,1))
km0 <- survival::survfit(survival::Surv(dias, evento) ~ 1, data=mini)
summary(km0)      # n.risk, n.event, survival en cada tiempo
km0               # incluye la mediana
plot(km0, mark.time=TRUE, xlab="Días", ylab="S(t)")

# ---------- CASO 17 ----------
km <- survfit(Surv(dias, evento) ~ grupo, data=d)
plot(km, col=c("navy","darkorange","darkgreen"), lty=1:3, mark.time=TRUE,
     xlab="Días desde el ingreso", ylab="Probabilidad de seguir sin alta funcional")
legend("topright", levels(d$grupo), col=c("navy","darkorange","darkgreen"), lty=1:3)
lr <- survival::survdiff(survival::Surv(dias, evento) ~ grupo, data=d, rho=0)
lr
1 - pchisq(lr$chisq, df=2)
survminer::pairwise_survdiff(Surv(dias, evento) ~ grupo, data=d,
                             p.adjust.method="holm")   # pares con ajuste

# ---------- CASO 18 ----------
mc <- survival::coxph(survival::Surv(dias, evento) ~ grupo + edad + dolor0, data=d)
summary(mc)       # exp(coef) = HR; columnas lower/upper .95 = IC
cox.zph(mc)       # riesgos proporcionales (residuos de Schoenfeld)
plot(cox.zph(mc))
