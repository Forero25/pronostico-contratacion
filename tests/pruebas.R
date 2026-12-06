# Pruebas del modelo y de la lectura de datos, con datos sintéticos y sin red.
# Solo usan R base. Se corren desde la raíz del repositorio:
#   Rscript tests/pruebas.R
# Necesitan una sesión en UTF-8: el calendario trae tildes ("Año de elección presidencial").

Sys.setenv(ORIGEN_DATOS = paste0(normalizePath("tests/datos"), "/"))
source("R/modelo.R")
source("R/datos.R")

pruebas <- 0
probar <- function(nombre, codigo) {
  tryCatch({
    force(codigo)
    pruebas <<- pruebas + 1
    cat("ok  ", nombre, "\n")
  }, error = function(e) {
    cat("FALLA", nombre, ":", conditionMessage(e), "\n")
    quit(status = 1)
  })
}

# Serie sintética: logaritmo con nivel, efecto por mes, los dos efectos electorales conocidos
# y errores ARIMA(0,1,1). Así se sabe qué debería recuperar el modelo.
simular <- function(semilla = 1, enero = 1.0, restriccion = -0.5, ruido = 0.02) {
  set.seed(semilla)
  fechas <- seq(as.Date("2016-01-01"), as.Date("2025-12-01"), by = "month")
  mes <- as.integer(format(fechas, "%m"))
  estacional <- c(0.8, 0.3, 0.2, 0.1, 0, 0, -0.1, 0, 0, -0.1, -0.3, -0.6)[mes]
  x <- regresores(fechas, c(2018, 2022))
  e <- rnorm(length(fechas) + 1, sd = ruido)
  error <- cumsum(e[-1] - 0.5 * e[-length(e)])   # ARIMA(0,1,1) con theta = -0,5
  y <- 9 + estacional + enero * x[, "enero_eleccion"] + restriccion * x[, "restriccion"] + error
  data.frame(fecha = fechas, contratos = round(exp(y)))
}

probar("sumar_meses avanza por meses del calendario", {
  stopifnot(sumar_meses(as.Date("2024-01-01"), 1) == as.Date("2024-02-01"))
  stopifnot(sumar_meses(as.Date("2024-11-01"), 2) == as.Date("2025-01-01"))
  stopifnot(sumar_meses(as.Date("2024-01-01"), 12) == as.Date("2025-01-01"))
})

probar("regresores marcan enero y la Ley de Garantías solo en años de elección", {
  fechas <- seq(as.Date("2021-01-01"), as.Date("2022-12-01"), by = "month")
  x <- regresores(fechas, 2022)
  stopifnot(identical(colnames(x), c("enero_eleccion", "restriccion")))
  stopifnot(sum(x[, "enero_eleccion"]) == 1, x[13, "enero_eleccion"] == 1)
  stopifnot(sum(x[, "restriccion"]) == 5, all(x[14:18, "restriccion"] == 1))
  stopifnot(all(x[1:12, ] == 0))   # 2021 no es año de elección
})

probar("efectos_mes: once columnas y enero como referencia", {
  fechas <- seq(as.Date("2023-01-01"), as.Date("2023-12-01"), by = "month")
  m <- efectos_mes(fechas)
  stopifnot(ncol(m) == 11, identical(colnames(m)[1], "mes_2"))
  stopifnot(sum(m[1, ]) == 0, all(rowSums(m[-1, ]) == 1), all(diag(m[-1, ]) == 1))
})

probar("ingenuo estacional repite el último año, también más allá de 12 meses", {
  s <- simular()
  y <- log(s$contratos)
  n <- length(y)
  p <- ajustar("Ingenuo estacional", y, s$fecha, 14, c(2018, 2022))
  stopifnot(all.equal(p$media[1:12], y[(n - 11):n]), p$media[13] == y[n - 11], p$media[14] == y[n - 10])
  stopifnot(length(p$sd) == 14, all(p$sd == sd(y[13:n] - y[1:(n - 12)])), is.null(p$coef))
})

probar("el modelo con calendario recupera los efectos electorales simulados", {
  s <- simular()
  p <- ajustar("Estacional con calendario electoral", log(s$contratos), s$fecha, 12, c(2018, 2022, 2026))
  stopifnot(abs(p$coef[["enero_eleccion"]] - 1.0) < 0.1)
  stopifnot(abs(p$coef[["restriccion"]] - (-0.5)) < 0.1)
  stopifnot(all(p$se_coef > 0), length(p$media) == 12, all(diff(p$sd) >= 0))
})

probar("el modelo estacional no usa el calendario electoral", {
  s <- simular()
  p <- ajustar("Estacional", log(s$contratos), s$fecha, 6, c(2018, 2022))
  stopifnot(!any(c("enero_eleccion", "restriccion") %in% names(p$coef)), "mes_12" %in% names(p$coef))
})

probar("un regresor que nunca vale 1 en el entrenamiento se descarta sin error", {
  s <- simular(enero = 0, restriccion = 0)
  p <- ajustar("Estacional con calendario electoral", log(s$contratos), s$fecha, 12, integer(0))
  stopifnot(!any(c("enero_eleccion", "restriccion") %in% names(p$coef)), length(p$media) == 12)
})

probar("pronosticar: fechas siguientes, contratos positivos e intervalo ordenado", {
  s <- simular()
  f <- pronosticar("Estacional con calendario electoral", s, 12, c(2018, 2022, 2026))
  t <- f$tabla
  stopifnot(nrow(t) == 12, t$fecha[1] == as.Date("2026-01-01"), t$fecha[12] == as.Date("2026-12-01"))
  stopifnot(all(t$pronostico > 0), all(t$inferior < t$pronostico), all(t$pronostico < t$superior))
  # 2026 es año de elección: enero sube y febrero a junio bajan frente a un modelo sin calendario
  sin <- pronosticar("Estacional", s, 12, c(2018, 2022, 2026))$tabla
  stopifnot(t$pronostico[1] > sin$pronostico[1], all(t$pronostico[2:6] < sin$pronostico[2:6]))
})

probar("un nivel más alto da un intervalo más ancho con el mismo centro", {
  s <- simular()
  a <- pronosticar("Estacional", s, 6, c(2018, 2022), nivel = 0.8)$tabla
  b <- pronosticar("Estacional", s, 6, c(2018, 2022), nivel = 0.95)$tabla
  stopifnot(all.equal(a$pronostico, b$pronostico), all(b$inferior < a$inferior), all(b$superior > a$superior))
})

probar("cargar_datos filtra meses incompletos, ordena y agrega la próxima elección", {
  d <- cargar_datos()
  stopifnot(nrow(d$serie) == 3, inherits(d$serie$fecha, "Date"), !is.unsorted(d$serie$fecha))
  stopifnot(identical(d$serie$contratos, c(100L, 200L, 300L)))
  stopifnot(length(d$anios_eleccion) == 3, all(d$anios_eleccion == c(2018, 2022, 2026)))
  stopifnot(inherits(d$retro$origen, "Date"), inherits(d$retro$fecha, "Date"))
  stopifnot(d$resumen[["total_12_meses"]] == 1000, d$elegido == "Estacional con calendario electoral")
  stopifnot(d$elegido %in% MODELOS)
})

cat(pruebas, "pruebas en verde\n")
