
# Correlaciones entre variables: ----

# Tabla de correlaciones variable:

tabla.corr <- crear.lista.corr(peliculas)[[1]]

# Matriz de correlaciones entre variables númericas de la data:

matriz.corr.variables <- crear.lista.corr(peliculas)[[2]]

diag(matriz.corr.variables) <- 0

# Máximas correlaciones:
cor.maximas <- apply(matriz.corr.variables, 2, max, na.rm = TRUE)

# Correlaciones minimas: 
cor.minimas <- apply(matriz.corr.variables, 2, min, na.rm = TRUE)



# Análisis exploratorio de correlación entre entre discrepancias en calificaciones: ----


peliculas.discrepancias <- peliculas %>%
  mutate(
    discrepancia = IMDB_Rating - Meta_score / 10,
    discrepancia.abs = abs(discrepancia)
  )


# Creamos la tabla de correlación entre las discrepancias en calificaciones:

tabla.corr.discrepancia <- peliculas.discrepancias %>%
  transmute(
    Año = Released_Year,
    Votos = log(No_of_Votes),
    Taquilla = log1p(Gross),
    Discrepancia = discrepancia,
    Discrepancia.abs = discrepancia.abs
  ) %>%
  cor(
    method = "pearson",
    use = "pairwise.complete.obs"
  )

tabla.corr.discrepancia <- tabla.corr.discrepancia[
  c("Año", "Votos", "Taquilla"),
  c("Discrepancia", "Discrepancia.abs")
]
