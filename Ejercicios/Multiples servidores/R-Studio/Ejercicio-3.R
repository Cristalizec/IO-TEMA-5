# ==========================================
#   EJERCICIO 3 - M/M/s (RESTAURANTE)
#   SOLO BASE R - SIN LIBRERÍAS
# ==========================================

# Parámetros del ejercicio
lambda <- 40   # tasa de llegada (clientes por hora)
mu     <- 15   # tasa de servicio por caja (por hora)
s      <- 4    # número de cajas

# ------------------------------------------
# Cálculos del modelo M/M/s
# ------------------------------------------

a   <- lambda / mu         # tráfico ofrecido
rho <- a / s               # utilización por servidor

if (rho >= 1) {
  stop("El sistema NO es estable porque rho >= 1")
}

# Calcular P0
sum1 <- 0
for (n in 0:(s-1)) {
  sum1 <- sum1 + (a^n) / factorial(n)
}
term_s <- (a^s) / (factorial(s) * (1 - rho))
P0 <- 1 / (sum1 + term_s)

# Probabilidad de esperar (Erlang C)
Pw <- (a^s / factorial(s)) * (1 / (1 - rho)) * P0

# Métricas
Lq <- Pw * rho / (1 - rho)   # clientes promedio en cola
L  <- Lq + a                 # clientes promedio en el sistema
Wq <- Lq / lambda            # tiempo promedio en cola (horas)
W  <- Wq + 1 / mu            # tiempo promedio en sistema (horas)

# ------------------------------------------
# Mostrar resultados en consola
# ------------------------------------------
cat("\n========= RESULTADOS M/M/s - EJERCICIO 3 =========\n")
cat("lambda (tasa llegada):          ", lambda, "\n")
cat("mu (tasa servicio):             ", mu, "\n")
cat("s (servidores):                 ", s, "\n\n")

cat("a  (tráfico ofrecido):          ", round(a, 4), "\n")
cat("rho (utilización por server):   ", round(rho, 4), "\n")
cat("P0 (sistema vacío):             ", round(P0, 4), "\n")
cat("Pw (prob. esperar):             ", round(Pw, 4), "\n")
cat("Lq (clientes en cola):          ", round(Lq, 4), "\n")
cat("L  (clientes en sistema):       ", round(L, 4), "\n")
cat("Wq (tiempo en cola, horas):     ", round(Wq, 4), "\n")
cat("W  (tiempo en sistema, horas):  ", round(W, 4), "\n")

cat("\n--- Tiempos en minutos ---\n")
cat("Wq:", round(Wq * 60, 2), "min\n")
cat("W :", round(W  * 60, 2), "min\n")

# ------------------------------------------
#  GRÁFICA P(n) PARA n = 0 A 20
# ------------------------------------------

max_n <- 20
n <- 0:max_n
Pn <- numeric(length(n))

for (i in seq_along(n)) {
  k <- n[i]
  if (k < s) {
    Pn[i] <- (a^k / factorial(k)) * P0
  } else {
    Pn[i] <- (a^k / (factorial(s) * s^(k - s))) * P0
  }
}

plot(n, Pn, type="h", lwd=4,
     main=paste("Distribución P(n) - M/M/", s, " (Ejercicio 3)", sep=""),
     xlab="Número de clientes en sistema (n)",
     ylab="P(n)")

points(n, Pn, pch=19)

cat("\n========= Probabilidades P(n) =========\n")
for (i in 1:length(n)) {
  cat("P(", n[i], ") = ", round(Pn[i], 4), "\n")
}
