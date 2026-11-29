
#Correlaciones entre variables: ----

#Tabla de correlaciones variable:

tabla.corr <- crear.lista.corr(peliculas)[[1]]

#Matriz de correlaciones entre variables númericas de la data:

matriz.corr.variables <- crear.lista.corr(peliculas)[[2]]

diag(matriz.corr.variables) <- 0

#Máximas correlaciones:
cor.maximas <- apply(matriz.corr.variables, 2, max, na.rm = TRUE)

#Correlaciones minimas: 
cor.minimas <- apply(matriz.corr.variables, 2, min, na.rm = TRUE)



## Análisis exploratorio de correlación público(imdb) contra la critica (meta score): ----


peliculas.discrepancias <- peliculas %>%
  mutate(
    discrepancia = IMDB_Rating - Meta_score / 10,
    discrepancia.abs = abs(discrepancia)
  )


# Creamos la tabla de correlación entre discrepancias entre crítica y público, 
# con las demás variables numericas de la data:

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


#Agrupamos por grupo de valoración por mediana de critica:

mediana.imdb <- median(peliculas$IMDB_Rating, na.rm = TRUE)
mediana.meta <- median(peliculas$Meta_score, na.rm = TRUE)

peliculas.discrepancias <- peliculas.discrepancias %>%
  mutate(
    grupo.valoracion = case_when(
      is.na(IMDB_Rating) | is.na(Meta_score) ~ NA_character_,
      
      IMDB_Rating >= mediana.imdb &
        Meta_score >= mediana.meta ~ "Alta en ambas",
      
      IMDB_Rating < mediana.imdb &
        Meta_score < mediana.meta ~ "Baja en ambas",
      
      IMDB_Rating >= mediana.imdb &
        Meta_score < mediana.meta ~ "Alta solo en IMDb",
      
      IMDB_Rating < mediana.imdb &
        Meta_score >= mediana.meta ~ "Alta solo en Meta Score"
    )
  )


resultados.valoracion <- peliculas.discrepancias %>%
  filter(!is.na(grupo.valoracion)) %>%
  group_by(grupo.valoracion) %>%
  summarise(
    peliculas = n(),
    imdb = mean(IMDB_Rating),
    meta = mean(Meta_score),
    discrepancia = mean(discrepancia),
    votos = median(No_of_Votes, na.rm = TRUE),
    taquilla = median(Gross, na.rm = TRUE),
    año = median(Released_Year, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    porcentaje = peliculas / sum(peliculas) * 100
  )
