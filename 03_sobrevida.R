set.seed(2026)
# library(here)  # opcional: install.packages("here")
library(survival)

# ===== Caso 16 =====
mini <- data.frame(dias=c(2,4,5,7,8,10), evento=c(1,0,1,1,0,1))
km0 <- survival::survfit(survival::Surv(dias, evento) ~ 1, data=mini)
summary(km0)      # n.risk, n.event, survival en cada tiempo
km0               # incluye la mediana
plot(km0, mark.time=TRUE, xlab="Días", ylab="S(t)")

# ===== Caso 17 =====
km <- survfit(Surv(dias, evento) ~ grupo, data=d)
plot(km, col=c("navy","darkorange","darkgreen"), lty=1:3, mark.time=TRUE,
     xlab="Días desde el ingreso", ylab="Probabilidad de seguir sin alta funcional")
legend("topright", levels(d$grupo), col=c("navy","darkorange","darkgreen"), lty=1:3)
lr <- survival::survdiff(survival::Surv(dias, evento) ~ grupo, data=d, rho=0)
lr
1 - pchisq(lr$chisq, df=2)
survminer::pairwise_survdiff(Surv(dias, evento) ~ grupo, data=d,
                             p.adjust.method="holm")   # pares con ajuste

# ===== Caso 18 =====
mc <- survival::coxph(survival::Surv(dias, evento) ~ grupo + edad + dolor0, data=d)
summary(mc)       # exp(coef) = HR; columnas lower/upper .95 = IC
cox.zph(mc)       # riesgos proporcionales (residuos de Schoenfeld)
plot(cox.zph(mc))
