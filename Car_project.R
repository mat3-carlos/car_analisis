datos_coches <- read_csv("filtered_gasoline_cars.csv")

library(dplyr)
library(psych)
library(moments)

tabla <- datos_coches %>%
  summarise(
    N_objetos = n(),
    Minimo = min(comb_co2, na.rm = TRUE),
    Maximo = max(comb_co2, na.rm = TRUE),
    Rango = Maximo - Minimo,
    Media = mean(comb_co2, na.rm = TRUE),
    Mediana = median(comb_co2, na.rm = TRUE),
    Desv_Estandar = sd(comb_co2, na.rm = TRUE),
    Varianza = var(comb_co2, na.rm = TRUE),
    Coef_Variacion = (Desv_Estandar / Media) * 100,
    Cuartil_1 = quantile(comb_co2, 0.25, na.rm = TRUE),
    Cuartil_3 = quantile(comb_co2, 0.75, na.rm = TRUE),
    Rango_Intercuartilico = IQR(comb_co2, na.rm = TRUE),
    Asimetria = skewness(comb_co2, na.rm = TRUE),
    Curtosis = kurtosi(comb_co2, na.rm = TRUE)
  )

n_clases = sqrt(length(datos_coches$comb_co2))
print(n_clases)
t(tabla)

n_clases_fd <- nclass.FD(datos_coches$comb_co2)


hist(datos_coches$comb_co2, breaks = n_clases_fd, 
     prob = TRUE,
     main = "Histograma Co2", col = "skyblue", 
     xlab = "Gramos de CO2 por milla recorrida",
     ylab = "Densidad")

x <- seq(min(datos_coches$comb_co2), max(datos_coches$comb_co2), length = 100)
y <- dnorm(x, mean = mean(datos_coches$comb_co2), sd = sd(datos_coches$comb_co2))
lines(x,y, col = "blue", lwd = 2)

boxplot(datos_coches$comb_co2,
        main = "Distribución de CO2 (Boxplot)",
        xlab = "Gramos de CO2 por milla",
        col = "skyblue",
        border = "black",
        horizontal = TRUE,
        outcol = "red",
        outpch = 4,      
        outcex = 0.7)