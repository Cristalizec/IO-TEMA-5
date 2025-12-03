# ================================
#  MODELO M/M/1 (BASE R SOLAMENTE)
# ================================

# Parámetros del ejercicio
lambda <- 15   # tasa de llegada
mu     <- 20   # tasa de servicio

# Utilización
rho <- lambda / mu

# Métricas M/M/1
L  <- rho / (1 - rho)
Lq <- rho^2 / (1 - rho)
W  <- 1 / (mu - lambda)
Wq <- lambda / (mu * (mu - lambda))

# --------------------------------
#  RESULTADOS EN CONSOLA
# --------------------------------
cat("\n========= RESULTADOS M/M/1 (BASE R) =========\n")
cat("Tasa de llegada (lambda): ", lambda, "\n")
cat("Tasa de servicio (mu):   ", mu, "\n")
cat("Utilización (rho):       ", round(rho, 4), "\n")
cat("L  (clientes en sistema):", round(L, 4), "\n")
cat("Lq (clientes en cola):   ", round(Lq, 4), "\n")
cat("W  (tiempo en sistema):  ", round(W, 4), " horas\n")
cat("Wq (tiempo en cola):     ", round(Wq, 4), " horas\n")


# --------------------------------
#  GRÁFICA PROBABILIDADES P(n)
# --------------------------------

# Probabilidades desde n = 0 a 10
n <- 0:10
Pn <- (1 - rho) * rho^n

# Crear gráfica tipo "lollipop"
plot(n, Pn, type = "h", lwd = 4, col = "blue",
     main = "Distribución de Probabilidad P(n) - M/M/1",
     xlab = "Número de clientes en el sistema (n)",
     ylab = "Probabilidad P(n)")

points(n, Pn, pch = 19, col = "red")

# Mostrar tabla de probabilidades
cat("\n========= Probabilidades P(n) =========\n")
for(i in 1:length(n)){
  cat("P(", n[i], ") = ", round(Pn[i], 4), "\n")
}
