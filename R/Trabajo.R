# Ángela Herrera García_Trabajo2.R
# Trabajo final Bioinformática - Curso 25/26
# Análisis de parámetros biomédicos por tratamiento

# 1. Cargar librerías (si necesarias) y datos del archivo "datos_biomed.csv". (0.5 pts)
library(ggplot2)#gráficos mas avanzados
library(dplyr)#manipular y transformar datos
install.packages("readr")
library("readr")#leer archivos en csv
data = read_csv("datos_biomed.csv")
install.packages("RColorBrewer")
library("RColorBrewer")#paletas de colores bonitas

# 2. Exploración inicial con las funciones head(), summary(), dim() y str(). ¿Cuántas variables hay? ¿Cuántos tratamientos? (0.5 pts)
# Hay 5 variables ya que dim nos devuelve [1] 100  5
# Hay 3 tratamiento Tratamiento A, Tratamiento B y placebo
datos <- read.csv("datos_biomed.csv", header = TRUE, sep = ",")
head(datos)#muestra las primeras filas del dataset
summary(datos)#resumen estadística
dim(datos)#dimensiones
str(datos)#estructura
unique(datos$Tratamiento)#poder visualizar cuantos tratamientos unicos hay(buscado en internet para contestar la pregunta)

# 3. Una gráfica que incluya todos los boxplots por tratamiento. (1 pt)
#la función par me agrupa los tres boxplots
par(mfrow = c(1, 3))
boxplot(Glucosa ~ Tratamiento, data = datos,
main = "Glucosa por tratamiento",
xlab = "Tratamiento", ylab = "Glucosa",
col = brewer.pal(length(unique(datos$Tratamiento)),"Greens"))

boxplot (Presion ~ Tratamiento, data = datos,
main = "Presión por tratamiento",
xlab ="Tratamiento", ylab = "Presion",
col = brewer.pal(length(unique(datos$Tratamiento)),"Oranges"))

boxplot (Colesterol ~Tratamiento, data = datos,
main = "Colesterol por tratamiento",
xlab = "Tratamiento", ylab = "Colesterol",
col = brewer.pal(length(unique(datos$Tratamiento)),"Purples"))

# 4. Realiza un violin plot (investiga qué es). (1 pt)
#Es un método para la visualización de datos numéricos entre variables, muestra la mediana y el rango intercuartílico
ggplot(datos, aes(x = Tratamiento, y = Glucosa, fill = Tratamiento)) +
geom_violin(trim = FALSE) +
geom_boxplot(width = 0.1, fill = "white") +
scale_fill_brewer(palette = "Greens") +
labs(title = "Violin Plot de Glucosa por Tratamiento") +
theme_minimal()

# 5. Realiza un gráfico de dispersión "Glucosa vs Presión". Emplea legend() para incluir una leyenda en la parte inferior derecha. (1 pt)
colores<-c("lightgreen","blue", "salmon")
plot(datos$Glucosa, datos$Presion,
col = colores[as.numeric(as.factor(datos$Tratamiento))], 
pch = 19,#tamaño dots
xlab = "Glucosa", ylab = "Presión",
main = "Glucosa vs Presión por Tratamiento")
#leyenda
legend("bottomright", legend = levels(as.factor(datos$Tratamiento)),
col = colores, pch = 19)

# 6. Realiza un facet Grid (investiga qué es): Colesterol vs Presión por tratamiento. (1 pt)
#permite la creacción de múltiples gráficos a la vez en una rejilla para compararlos
ggplot(datos, aes(x = Colesterol, y = Presion)) +
geom_point(color = "violet", size = 2) +
facet_wrap(~Tratamiento) +
labs(title = "Colesterol vs Presión por Tratamiento") +
theme_minimal()

# 7. Realiza un histogramas para cada variable. (0.5 pts)
hist(datos$Glucosa, main = "Histograma Glucosa", xlab = "Glucosa", col = "lightgreen")
hist(datos$Presion, main = "Histograma Presión", xlab = "Presion", col = "orange")
hist(datos$Colesterol, main = "Histograma Colesterol", xlab = "Colesterol", col = "violet")

# 8. Crea un factor a partir del tratamiento. Investiga factor(). (1 pt)
datos$Tratamiento <- factor(datos$Tratamiento)
str(datos$Tratamiento)
#comprobación de correcto funcionamiento
is.factor(datos$Tratamiento)

# 9. Obtén la media y desviación estándar de los niveles de glucosa por tratamiento. Emplea aggregate() o apply(). (0.5 pts)
aggregate(Glucosa ~ Tratamiento, data = datos, FUN = mean)
#media= FarmacoA 110.4750   FarmacoB 105.5839   Placebo 103.0455
aggregate(Glucosa ~ Tratamiento, data = datos, FUN = sd)
#desviación estándar=  FarmacoA 13.58309   FarmacoB 12.15064    Placebo 17.18486

# 10. Extrae los datos para cada tratamiento y almacenalos en una variable. Ejemplo todos los datos de Placebo en una variable llamada placebo. (1 pt)
placebo <- subset(datos, Tratamiento == "Placebo")
farmacoA <- subset(datos, Tratamiento == "FarmacoA")
farmacoB <- subset(datos, Tratamiento == "FarmacoB")
#comprobación
head(placebo)
head(farmacoA)
head(farmacoB)

# 11. Evalúa si los datos siguen una distribución normal y realiza una comparativa de medias acorde. (1 pt)
#para comprobar la distribución realizamos un shapiro
shapiro.test(datos$Glucosa)
shapiro.test(datos$Presion)
shapiro.test(datos$Colesterol)

#compruebo si sigue distribución normal, en este caso si porque todos los pvalus son > 0.05
#quito las columnas que no necesito para analizar en cada caso una sola condición

# solo column glucosa
placebo_sologlu = placebo[, -c(4,5)]
placebo_sologlu
farmacoA_sologlu = farmacoA[, -c(4,5)]
farmacoA_sologlu
farmacoB_sologlu = farmacoB[, -c(4,5)]
farmacoB_sologlu
#realización del t-test entre todas las comparaciones posibles entre todos los grupos
t.test(placebo_sologlu[,3],farmacoA_sologlu[,3])#estamos comparando las medias de la glucosa entre el grupo placebo y el farmacoA, da un resultado mayor en la del fármaco
t.test(placebo_sologlu[,3],farmacoB_sologlu[,3])#en este caso comparamos glucosa entre placebo y fármacoB y sa mayor la del fármacoB
t.test(farmacoA_sologlu[,3],farmacoB_sologlu[,3])#en este caso comparamos ambos fármacos y da mayor el A


#solo colum presión
placebo_solopre = placebo[, -c(3,5)]
placebo_solopre
farmacoA_solopre = farmacoA[, -c(3,5)]
farmacoA_solopre
farmacoB_solopre = farmacoB[, -c(3,5)]
farmacoB_solopre
t.test(placebo_solopre[,3],farmacoA_solopre[,3])#comparamos la presión entre  placebo con el fármacoA, y da mayor el fármaco A
t.test(placebo_solopre[,3],farmacoB_solopre[,3])#comparamos el placebo con el fármacoB, da mayor el fármaco B
t.test(farmacoA_solopre[,3],farmacoB_solopre[,3])#comparamos ambos fármacos y da mayor el B


#solo colum colesterol
placebo_solocol = placebo[, -c(3,4)]
placebo_solocol
farmacoA_solocol = farmacoA[, -c(3,4)]
farmacoA_solocol
farmacoB_solocol = farmacoB[, -c(3,4)]
farmacoB_solocol
t.test(placebo_solocol[,3],farmacoA_solocol[,3])#comparamos el col es el grupo placebo y en el fármacoA, da mayor en el fármacoA
t.test(placebo_solocol[,3],farmacoB_solocol[,3])#comparamos entre placebo y fármacoB, da mayor el fármacoB
t.test(farmacoA_solocol[,3],farmacoB_solocol[,3])comparamos ambos fármacos y da mayor el A

# 12. Realiza un ANOVA sobre la glucosa para cada tratamiento. (1 pt)
#ANOVA significa análisis de la varianza, compara entre los grupos para ver si alguno es significamente diferente
anova_glucosa = aov(Glucosa ~ Tratamiento, data = datos)
summary(anova_glucosa)


