#Revisión de codirectores: ----

#En las películas codirigidas, la base registra a los codirectores en las
#primeras posiciones del reparto (Star1, Star2, ...). Como el análisis de
#protagonistas solo incluye personas con al menos tres películas, basta con
#revisar los primeros intérpretes que cumplen esa condición.

#Este script no se usa en el informe: genera la lista que se revisó a mano.
#El resultado de la revisión está en 01_funciones_auxiliares.R (vector
#codirectores y función corregir.protagonista).

library(readr)
library(dplyr)

df.original <- read_csv("data/imdb_top_1000.csv")

#Primeros intérpretes con al menos tres películas con ingresos disponibles:
interpretes.revisar <- df.original %>%
  filter(!is.na(Gross)) %>%
  count(Star1, sort = TRUE) %>%
  filter(n >= 3)

interpretes.revisar

#Resultado de la revisión: Joe Russo, Ethan Coen y John Musker son
#codirectores y no intérpretes. Sus películas:
df.original %>%
  filter(Star1 %in% c("Joe Russo", "Ethan Coen", "John Musker")) %>%
  select(Series_Title, Director, Star1, Star2, Star3, Star4)
