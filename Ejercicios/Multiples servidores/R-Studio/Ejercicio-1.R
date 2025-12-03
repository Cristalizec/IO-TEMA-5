# ==========================================
#   EJERCICIO 1 - M/M/s (CALL CENTER)
#   SOLO BASE R - SIN LIBRERÍAS
# ==========================================

# Parámetros del ejercicio
lambda <- 30   # tasa de llegada (llamadas por hora)
mu     <- 12   # tasa de servicio por servidor (llamadas por hora)
s      <- 3    # número de servidores

# ------------------------------------------
# Cálculos del modelo M/M/s
# ------------------------------------------

a   <- lambda / mu         # tráfico ofrecido
rho <- a / s               # utilización por servidor

if (rho >= 1) {
  stop("El sistema NO es estable porque rho >= 1")
}

# Calcular P0 (prob de 0 clientes en el sistema)
sum1 <- 0
for (n in 0:(s-1)) {
  sum1 <- sum1 + (a^n) / factorial(n)
}
term_s <- (a^s) / (factorial(s) * (1 - rho))
P0 <- 1 / (sum1 + term_s)

# Probabilidad de esperar (Erlang C)
Pw <- (a^s / factorial(s)) * (1 / (1 - rho)) * P0

# Métricas principales
Lq <- Pw * rho / (1 - rho)   # clientes promedio en cola
L  <- Lq + a                 # clientes promedio en el sistema
Wq <- Lq / lambda            # tiempo promedio en cola (horas)
W  <- Wq + 1 / mu            # tiempo promedio en el sistema (horas)

# ------------------------------------------
# Mostrar resultados en consola
# ------------------------------------------
cat("\n========= RESULTADOS M/M/s - EJERCICIO 1 =========\n")
cat("lambda (tasa de llegada):        ", lambda, "\n")
cat("mu (tasa de servicio por serv):  ", mu, "\n")
cat("s (servidores):                  ", s, "\n\n")

cat("a  (tráfico ofrecido):           ", round(a, 4), "\n")
cat("rho (utilización por servidor):  ", round(rho, 4), "\n")
cat("P0 (sistema vacío):              ", round(P0, 4), "\n")
cat("Pw (prob. de esperar):           ", round(Pw, 4), "\n")
cat("Lq (clientes en cola):           ", round(Lq, 4), "\n")
cat("L  (clientes en sistema):        ", round(L, 4), "\n")
cat("Wq (tiempo en cola, horas):      ", round(Wq, 4), "\n")
cat("W  (tiempo en sistema, horas):   ", round(W, 4), "\n")

# También en minutos (por comodidad)
cat("\n--- Tiempos en minutos ---\n")
cat("Wq:", round(Wq * 60, 2), "min\n")
cat("W :", round(W  * 60, 2), "min\n")

# ------------------------------------------
#  GRÁFICA DE P(n) PARA n = 0..N
# ------------------------------------------

max_n <- 20          # máximo número de clientes a graficar
n <- 0:max_n
Pn <- numeric(length(n))

for (i in seq_along(n)) {
  k <- n[i]
  if (k < s) {
    # para n < s
    Pn[i] <- (a^k / factorial(k)) * P0
  } else {
    # para n >= s
    Pn[i] <- (a^k / (factorial(s) * s^(k - s))) * P0
  }
}

# Gráfica de P(n)
plot(n, Pn, type = "h", lwd = 4,
     main = paste("Distribución P(n) - M/M/", s, " (Ejercicio 1)", sep = ""),
     xlab = "Número de clientes en el sistema (n)",
     ylab = "P(n)")

points(n, Pn, pch = 19)

cat("\n========= Probabilidades P(n) =========\n")
for (i in 1:length(n)) {
  cat("P(", n[i], ") = ", round(Pn[i], 4), "\n")
}
