library(ggplot2)

# creación del dataframe con los datos proporcionados, la columna de 2020 se genera más adelante
datos <- data.frame(
  "indicador" = as.character(c("HC", "HI", "HT", "HTP", "U6E", "UI6E", "UCHE", "UITI", "UIFH", "UTC6E")),
  "2015" = c(44.9, 39.2, 93.5, 43.7, 51.3, 57.4, 51.3, 12.8, 29.1, 71.5),
  "2016" = c(45.6, 47, 93.1, 52.1, 47, 59.5, 52.2, 14.7, 20.5, 73.6),
  "2017" = c(45.4, 50.9, 93.2, 49.5, 45.3, 63.9, 46.8, 20.4, 16.7, 72.2),
  "2018" = c(44.9, 52.9, 92.9, 47.3, 45, 65.8, 46.7, 23.7, 13.4, 73.5),
  "2019" = c(44.3, 56.4, 92.5, 45.9, 43, 70.1, 44.6, 27.2, 10.7, 75.1)
)

#declaracion del factor alpha de suavizamiento 
alpha <- 0.3

#funcion de suavizamiento exponencial simple (SES)
suave <- function(series, alpha){
 SES <- numeric(length(series))
 SES[1] <- series[1]
 for (t in 2:length(series)){
   SES[t] <- alpha * series[t] + (1 - alpha) * SES[t - 1]
 }
 return(SES)
}

#iteraciones de suavizamiento a cada fila del dataframe
for (i in 1:nrow(datos)){
 series <- as.numeric(datos[i, 2:6])
 suavizado <- suave(series, alpha)
 datos[i, "2020"] <- suavizado[length(suavizado)]
}

#se imprime en consola el dataframe actualizado con los pronosticos para 2020
print(datos)

#generacion de grafica con líneas de los datos generados
dfMelt <- reshape2::melt(datos, id.vars = "indicador")
ggplot(dfMelt, aes(x= variable, y= value, color= indicador, group= indicador)) + 
 geom_line() +
 geom_point() +
 labs(title="Evolución de los indicadores (2015-2020)", x="Año", y="Valor") + 
 theme_minimal()
