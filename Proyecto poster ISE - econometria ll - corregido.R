install.packages("readxl")
install.packages("forecast")
install.packages("tseries")
install.packages("ggplot2")
install.packages("FinTS")
install.packages("boot")
install.packages("sandwich")
install.packages("here")
install.packages("fs")
rm(list = ls())
library(readxl)
library(forecast)
library(tseries)
library(ggplot2)
library(lmtest)
library(FinTS)
library(boot)
library(sandwich)
library(here)
library(fs)
getwd()
list.files(full.names = TRUE)
ruta_excel <- here("anex-ISE-9actividades-mar2026.xlsx")
ise <- read_xlsx(ruta_excel, sheet = 5)


iseC_ts <-ts(ise$`Indicador de Seguimiento a la Economía`,
             start = c(2005,1),
             frequency = 12)
plot(iseC_ts,
     main = "Índice de Seguimiento a la Economía (ISE Ajustada)",
     ylab = "`Indice de Seguimiento a la Economía`",
     xlab = "Tiempo",
     col = "blue",
     lwd = 2)

iseA_ts <- ts(ise$`Indicador de Seguimiento a la Economía`,
              start = c(2005,1),
              end =  c(2020,02),
              frequency = 12)

plot(iseA_ts,
     main = "ISE Ajustada",
     ylab = "Indice de Seguimiento a la Economía",
     xlab = "Tiempo",
     col = "purple",
     lwd = 2)

acf(iseA_ts,
    main = "FAC del ISE ajustada")

pacf(iseA_ts,
     main = "FACP del ISE ajustada")

#diferenciamos
d_iseA <- diff(iseA_ts)

plot(d_iseA,
     main = "Primera diferencia del ISE ajustada",
     ylab = "Δ(ISE)",
     xlab = "Tiempo",
     col = "red",
     lwd = 2)

acf(d_iseA,
    main = "FAC del ISE",
    ylim = c(-1,1),
    xlim = c(0,1.5))

pacf(d_iseA,
     main = "FACP del ISE",
     ylim = c(-1, 1),
     xlim = c(0, 1.5))

modelo1 <- Arima(d_iseA,
                 order = c(2,0,1))
modelo2 <- Arima(d_iseA,
                 order = c(1,0,1))
modelo3 <- Arima(d_iseA,
                 order = c(1,0,2))
modelo4 <- Arima(d_iseA,
                 order = c(3,0,1))
modelo5 <- Arima(d_iseA,
                 order = c(3,0,0))
modelo6 <- Arima(d_iseA,
                 order = c(2,0,0))
modelo7 <- Arima(d_iseA,
                 order = c(0,0,2))

AIC(modelo1, modelo2, modelo3, modelo4, modelo5, modelo6, modelo7)

BIC(modelo1, modelo2, modelo3, modelo4, modelo5, modelo6, modelo7)

summary(modelo6)
coeftest(modelo6)

adf.test(d_iseA)

residuos6 <- residuals(modelo6)

ArchTest(residuos6)

Box.test(residuos6,
         lag=6,
         type = "Ljung-Box")
acf(residuos6,
    main = "FAC residuos",
    ylim = c(-1,1),
    xlim = c(0,1.5))
for (i in 1:40) {print(ArchTest(residuos6, lags = i))}
for (i in 1:40){print(Box.test(residuos6, lag=i, type = "Ljung-Box"))}

jarque.bera.test(residuos6)

qqnorm(residuals(modelo6))
qqline(residuals(modelo6), col = "red")


pronostico <- forecast(modelo6,h = 10, bootstrap = TRUE, npaths = 5000)
print(pronostico)

ultimo_nivel <- as.numeric(tail(iseA_ts, 1))

pf   <- as.numeric(pronostico$mean)
lo95 <- as.numeric(pronostico$lower[, 2])
hi95 <- as.numeric(pronostico$upper[, 2])

pf_nivel   <- ultimo_nivel + cumsum(pf)
lo95_nivel <- ultimo_nivel + cumsum(lo95)
hi95_nivel <- ultimo_nivel + cumsum(hi95)

fechas <- seq(as.Date("2020-03-01"),
              by = "month",
              length.out = 10)

tabla_pronosticos <- data.frame(
  Fecha      = format(fechas, "%b %Y"),
  Pronostico = round(pf_nivel, 4),
  Lo_95      = round(lo95_nivel, 4),
  Hi_95      = round(hi95_nivel, 4)
)
print(tabla_pronosticos)

plot(iseA_ts,
     main = "ISE Ajustada: Serie historica y pronostico en niveles",
     ylab = "ISE",
     xlab = "Tiempo",
     col  = "purple",
     lwd  = 2,
     xlim = c(2005, 2021),
     ylim = c(min(iseA_ts), max(hi95_nivel) + 2))

lines(ts(pf_nivel, start = c(2020,2), frequency = 10), col = "red", lwd = 2)
legend("topleft",
       legend = c("Histórico", "Pronostico"),
       col    = c("purple", "red"),
       lty    = c(1, 1),
       lwd    = 2)

reales_pandemia <- ts(ise$`Indicador de Seguimiento a la Economía`[184:193],
                      start = c(2020, 3),
                      frequency = 10)

reales_vector <- as.numeric(reales_pandemia)

gap <- data.frame(
  Fecha        = format(fechas, "%b %Y"),
  Real         = round(reales_vector, 4),
  Pronosticado = round(pf_nivel, 4),
  Gap_absoluto = round(reales_vector - pf_nivel, 4),
  Gap_pct      = round((reales_vector - pf_nivel) / pf_nivel * 100, 2)
)
print(gap)

cat("PROMEDIO DE ERROR:", round(mean(abs(gap$Gap_absoluto)), 4), "\n")
cat("ERROR PROMEDIO PORCENTUAL:", round(mean(abs(gap$Gap_pct)), 2), "%\n")
cat("ERROR TOTAL ACUMULADO:", round(sum(gap$Gap_absoluto), 4), "\n")

plot(iseA_ts,
     main = "ISE Ajustada: Pronostico vs Real (Pandemia)",
     ylab = "ISE", xlab = "Tiempo",
     col  = "purple", lwd = 2,
     xlim = c(2005, 2021),
     ylim = range(c(iseA_ts, pf_nivel, reales_vector, lo95_nivel, hi95_nivel)))

lines(ts(pf_nivel,   start = c(2020,3), frequency = 12), col = "red",  lwd = 2)
lines(ts(reales_vector, start = c(2020,3), frequency = 12), col = "darkgreen", lwd = 2, lty = 2)

polygon(
  c(time(ts(pf_nivel,   start = c(2020,3), frequency = 12)),
    rev(time(ts(reales_vector, start = c(2020,3), frequency = 12)))),
  c(pf_nivel, rev(reales_vector)),
  col = rgb(0, 0.5, 0, 0.2), border = NA
)

legend("topleft",
       legend = c("Historico", "Pronostico", "Real pandemia", "Gap"),
       col    = c("purple", "red", "darkgreen", "lightgreen"),
       lty    = c(1, 1, 2, 1),
       lwd    = 2)



