# =======================================
#  EJERCICIO M/M/1 #3 (BASE R SOLAMENTE)
# =======================================

lambda <- 18   # llegadas por hora
mu     <- 25   # servicio por hora

# Utilización
rho <- lambda / mu

# Métricas del sistema
L  <- rho / (1 - rho)
Lq <- rho^2 / (1 - rho)
W  <- 1 / (mu - lambda)
Wq <- lambda / (mu * (mu - lambda))

# Mostrar resultados
cat("\n========= RESULTADOS M/M/1 #3 =========\n")
cat("rho (utilización):        ", round(rho, 4), "\n")
cat("L (en sistema):           ", round(L, 4), "\n")
cat("Lq (en cola):             ", round(Lq, 4), "\n")
cat("W (tiempo en sistema):    ", round(W, 4), " horas\n")
cat("Wq (tiempo en cola):      ", round(Wq, 4), " horas\n")

# Probabilidades P(n) de 0 a 10
n <- 0:10
Pn <- (1 - rho) * rho^n

# Gráfica P(n)
plot(n, Pn, type="h", lwd=4, col="blue",
     main="Distribución P(n) - M/M/1 Ejercicio #3",
     xlab="n clientes en el sistema",
     ylab="P(n)")

points(n, Pn, pch=19, col="red")

cat("\n========= Probabilidades P(n) =========\n")
for(i in 1:length(n)){
  cat("P(", n[i], ") = ", round(Pn[i], 4), "\n")
}
