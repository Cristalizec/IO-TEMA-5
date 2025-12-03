# ================================
#  EJERCICIO M/M/1 #2  (BASE R)
# ================================

lambda <- 10   # llegadas por hora
mu     <- 15   # servicio por hora

# Utilización
rho <- lambda / mu

# Métricas M/M/1
L  <- rho / (1 - rho)
Lq <- rho^2 / (1 - rho)
W  <- 1 / (mu - lambda)
Wq <- lambda / (mu * (mu - lambda))

# Resultados
cat("\n========= RESULTADOS M/M/1 #2 =========\n")
cat("rho (utilización):        ", round(rho, 4), "\n")
cat("L (en sistema):           ", round(L, 4), "\n")
cat("Lq (en cola):             ", round(Lq, 4), "\n")
cat("W (tiempo en sistema):    ", round(W, 4), " horas\n")
cat("Wq (tiempo en cola):      ", round(Wq, 4), " horas\n")

# Probabilidades P(n) para n=0..10
n <- 0:10
Pn <- (1 - rho) * rho^n

# Gráfica
plot(n, Pn, type="h", lwd=4, col="blue",
     main="Distribución P(n) - M/M/1 Ejercicio #2",
     xlab="n clientes en el sistema",
     ylab="P(n)")

points(n, Pn, pch=19, col="red")

cat("\n========= Probabilidades P(n) =========\n")
for(i in 1:length(n)){
  cat("P(", n[i], ") = ", round(Pn[i], 4), "\n")
}
