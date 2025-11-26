library (e1071)
library (ggplot2)

# Importamos la base de datos al entorno directamente para evitar errores y le cambiamos el nombre
dataset <- winequalityN

# Rellenamos las celdas vacías y corregimos valores erróneos
dataset[,2:13] <- lapply (dataset[,2:13], as.numeric)

for (i in 2:13) {
  dataset[is.na(dataset[[i]]),i] <- median(dataset[[i]], na.rm=T)
}

for (i in 1:length(dataset$density)) {
  if (dataset$density[i]>=10) {
    dataset$density[i] <- dataset$density[i]/10
  } else if (dataset$density[i]>=100) {
    dataset$density[i] <- dataset$density[i]/100
  } 
}

for (i in 1:length(dataset$density)) {
  if (dataset$density[i]>=10) {
    dataset$density[i] <- dataset$density[i]/10
  }
}

# Calculamos los estadísticos principales de cada columna
estadisticos <- data.frame(estadisticos = c("Media", "Q1", "Mediana", "Q3", "Rango", "IQR", "Varianza", "Desv típica", "CV", "Skweness", "Curtosis"))

for (i in 2:13) {
  est_columna <- c()
  
  est_columna[1] <- mean(dataset[[i]])
  est_columna[2] <- quantile(dataset[[i]], probs=0.25)
  est_columna[3] <- median(dataset[[i]])
  est_columna[4] <- quantile(dataset[[i]], probs=0.75)
  est_columna[5] <- max(dataset[[i]]) - min(dataset[[i]])
  est_columna[6] <- est_columna[4] - est_columna[2]
  est_columna[7] <- var(dataset[[i]])
  est_columna[8] <- sd(dataset[[i]])
  est_columna[9] <- est_columna[8]/est_columna[1]
  est_columna[10] <- skewness(dataset[[i]])
  est_columna[11] <- kurtosis(dataset[[i]])
  
  estadisticos <- cbind(estadisticos, est_columna)
}

colnames(estadisticos) <- c("estadisticos", colnames(dataset)[2:13])
estadisticos_round <- cbind(estadisticos[,1] ,round(estadisticos[,2:13], 3))
colnames(estadisticos_round) <- c("estadisticos", colnames(dataset)[2:13])

# Construimos la matriz de correlaciones entre todas las variables
matriz_cor <- cor(dataset[,2:13], method="pearson")

# Visualización de gráficos
mean_quality <- mean(dataset$quality)
median_quality <- median(dataset$quality)

ggplot(dataset, aes(x = factor(quality), fill = ..count..)) +
  geom_bar() +
  scale_fill_gradient(low = "lightblue", high = "steelblue") +
  labs(title = "Distribución de la calidad del vino", x = "Calidad", y = "Frecuencia") +
  geom_text(aes(label = ..count..), stat = "count", vjust = -0.5, size = 3) + 
  geom_vline(aes(xintercept = mean_quality), color = "darkslateblue", linetype = "dashed") +
  geom_vline(aes(xintercept = median_quality), color = "darkslateblue", linetype = "dotted") +
  theme_minimal()

ggplot(dataset, aes(x = factor(quality), y = alcohol, fill = type)) +
  geom_boxplot() +
  labs(title = "Distribución del alcohol por calidad del vino y tipo de vino",
       x = "Calidad",
       y = "Alcohol (%)",
       fill = "Tipo de vino") +
  scale_fill_manual(values = c("steelblue", "lightblue")) + 
  theme_minimal()

ggplot(dataset, aes(x = alcohol, y = density, color = factor(quality), size = `total sulfur dioxide`)) +
  geom_point(alpha = 0.7) +
  labs(title = "Relación entre Alcohol y Densidad por Calidad y Dióxido de Azufre",
       x = "Alcohol (%)",
       y = "Densidad",
       color = "Calidad",
       size = "Dióxido de Azufre Total") +
  theme_minimal()

ggplot(dataset, aes(x = `citric acid`)) +
  geom_histogram(aes(fill = ..count..), bins = 30) + 
  scale_fill_gradient(low = "lightblue", high = "steelblue") + 
  labs(title = "Histograma de valores de Ácido Cítrico",
       x = "Ácido Cítrico",
       y = "Frecuencia") +
  theme_minimal()

alcohol_interval <- cut(dataset$alcohol, breaks=5)
density_interval <- cut(dataset$density, breaks=5)

tabla_densidad_alcohol <- table(alcohol_interval, density_interval)
chisq.test(tabla_densidad_alcohol)

ggplot(dataset, aes(x = alcohol_interval, y = density, fill = alcohol_interval)) +
  geom_violin() +
  scale_fill_brewer(palette = "Blues") + 
  labs(title = "Distribución de la densidad por porcentaje de alcohol",
       x = "Intervalos de alcohol",
       y = "Densidad",
       fill = "Intervalos de alcohol") +
  theme_minimal()

ggplot(dataset, aes(x = alcohol, y = density)) + 
  geom_point(color = "steelblue") +
  geom_smooth(method = "lm", se = FALSE, color = "darkslateblue") + 
  labs(title = "Distribución de la densidad por porcentaje de alcohol",
       x = "Alcohol (%)",
       y = "Densidad") +
  theme_minimal()

density_freq <- as.data.frame(table(density_interval))
colnames(density_freq) <- c("Intervalo", "Frecuencia")

ggplot(density_freq, aes(x = " ", y = Frecuencia, fill = Intervalo)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar(theta = "y") +
  scale_fill_brewer(palette = "Blues") + 
  labs(title = "Distribución de Densidad en Intervalos") +
  theme_minimal() +
  theme(axis.text.x = element_blank(),
        panel.grid = element_blank(),
        axis.ticks = element_blank())

alcohol_freq <- as.data.frame(table(alcohol_interval))
colnames(alcohol_freq) <- c("Intervalo", "Frecuencia")

ggplot(alcohol_freq, aes(x = " ", y = Frecuencia, fill = Intervalo)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar(theta = "y") +
  scale_fill_brewer(palette = "Blues") + 
  labs(title = "Distribución de Alcohol en Intervalos") +
  theme_minimal() +
  theme(axis.text.x = element_blank(),
        panel.grid = element_blank(),
        axis.ticks = element_blank())

# Regresión lineal simple
modelo <- lm(density ~ alcohol, data = dataset)
summary(modelo)

ggplot(dataset, aes(x = alcohol, y = density)) +
  geom_point(alpha = 0.5, color = "steelblue") +  
  geom_smooth(method = "lm", color = "darkslateblue", se = TRUE) +
  labs(title = "Regresión Lineal: Densidad vs. Alcohol",
       x = "Alcohol",
       y = "Densidad") +
  theme_minimal()

residuos <- rstandard(modelo)
valores_predichos <- fitted(modelo)
residuos_manuales <- dataset$density - valores_predichos
all.equal(residuos, residuos_manuales)

plot(valores_predichos, residuos, 
     xlab = "Valores Ajustados", 
     ylab = "Residuos", 
     main = "Gráfico de Residuos vs. Valores Ajustados",
     col = "steelblue")
abline(h = 0, col = "darkslateblue", lwd = 2)

hist(residuos, breaks = 30, col = "steelblue", main = "Distribución de los Residuos")

qqnorm(residuos)
qqline(residuos, col = "black", lwd = 2)

# Regresión lineal múltiple
modelo_mult <- lm(quality ~ alcohol + density + `volatile acidity` + `citric acid` 
                  + `residual sugar` + pH + sulphates, data = dataset)
summary(modelo_mult)

modelo_mult2 <- lm(quality ~ alcohol + `volatile acidity` + `citric acid` 
                   + `residual sugar` + pH + sulphates, data = dataset)
summary(modelo_mult2)

modelo_mult3 <- lm(quality ~ alcohol + `volatile acidity` + `residual sugar`
                  + pH + sulphates, data = dataset)
summary(modelo_mult3)

anova(modelo_mult2, modelo_mult)
anova(modelo_mult3, modelo_mult2)

par(mfrow = c(2,2))
plot(modelo_mult3)


