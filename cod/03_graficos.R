#Graficos: ----

color.enfasis <- "#1B6CA8"
color.contexto <- "grey75"
fuente.datos <- "Fuente: elaboración propia con datos de Kotal (2022)."

#Formato numérico con coma decimal, como en el texto del informe:
coma <- function(x, digitos = 2){
  format(round(x, digitos), nsmall = digitos, decimal.mark = ",")
}

#Tema común para todos los gráficos:
tema.informe <- theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.caption = element_text(colour = "grey40", hjust = 0),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    strip.text = element_text(face = "bold", hjust = 0)
  )


##Gráfico de duración: -----

#La duración es una variable ordinal: se mantiene el orden natural de los
#rangos. Se resaltan los rangos de 150 minutos o más.

promedio.general.imdb <- mean(df$IMDB_Rating, na.rm = TRUE)

grafico.duracion <- indicadores.duracion %>%
  mutate(
    destacado = Rango %in% c("150-179 min", "180 min o más"),
    etiqueta = paste0(coma(Calificacion_promedio), "  (n = ", Cantidad, ")")
  ) %>%
  ggplot(aes(x = Calificacion_promedio, y = Rango, colour = destacado)) +
  geom_vline(xintercept = promedio.general.imdb, linetype = "dashed",
             colour = "grey50") +
  geom_segment(aes(x = promedio.general.imdb, xend = Calificacion_promedio,
                   yend = Rango), linewidth = 1) +
  geom_point(size = 3) +
  geom_text(aes(x = pmax(Calificacion_promedio, promedio.general.imdb),
                label = etiqueta), hjust = -0.15, size = 3.3,
            colour = "grey30") +
  scale_colour_manual(values = c(`TRUE` = color.enfasis,
                                 `FALSE` = color.contexto),
                      guide = "none") +
  scale_x_continuous(labels = function(x) coma(x, 1),
                     expand = expansion(mult = c(0.05, 0.6))) +
  labs(
    title = "Las películas de 150 minutos o más tienen la mayor calificación promedio",
    subtitle = paste0("Calificación IMDb promedio por rango de duración; ",
                      "la línea punteada marca el promedio general (",
                      coma(promedio.general.imdb), ")"),
    x = "Calificación IMDb promedio (escala 0 a 10)",
    y = NULL,
    caption = fuente.datos
  ) +
  tema.informe


##Gráfico de décadas: -----

#Público (IMDb) y crítica (Metascore llevado a escala 0 a 10) por década. Se
#resalta la crítica, que es la serie que cambia; el público queda en gris.

datos.decadas <- bind_rows(
  resumen.decadas %>%
    transmute(decada, valor = imdb, serie = "Público"),
  resumen.decadas %>%
    transmute(decada, valor = metascore / 10, serie = "Crítica")
)

etiquetas.decadas <- datos.decadas %>%
  filter(decada == max(decada)) %>%
  mutate(ajuste = if_else(serie == "Crítica", -0.6, 1.6))

grafico.decadas <- datos.decadas %>%
  ggplot(aes(x = decada, y = valor, colour = serie)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_text(data = etiquetas.decadas, aes(label = serie, vjust = ajuste),
            hjust = -0.2, size = 3.3, fontface = "bold") +
  scale_colour_manual(values = c(Público = "grey55", Crítica = color.enfasis),
                      guide = "none") +
  scale_x_continuous(breaks = resumen.decadas$decada,
                     labels = paste0(resumen.decadas$decada, "s"),
                     expand = expansion(mult = c(0.03, 0.12))) +
  scale_y_continuous(labels = function(x) coma(x, 1)) +
  labs(
    title = "La crítica valora más los clásicos; el público, casi igual en todas las décadas",
    subtitle = "Calificación promedio por década de estreno: público (IMDb) y crítica (Metascore / 10)",
    x = "Década de estreno",
    y = "Calificación promedio",
    caption = fuente.datos
  ) +
  tema.informe +
  theme(panel.grid.major.y = element_line(colour = "grey90"))


##Gráficos análisis género: -----

#Representatividad por género: se resalta el género más frecuente.

top10 <- resultados.generos %>%
  arrange(desc(porcentaje)) %>%
  head(10) %>%
  mutate(destacado = porcentaje == max(porcentaje))

genero.principal <- top10$genero[1]
porcentaje.principal <- top10$porcentaje[1]

grafico.gen.representativos <- top10 %>%
  ggplot(aes(x = porcentaje, y = reorder(genero, porcentaje),
             fill = destacado)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(coma(porcentaje, 1), " %")),
            hjust = -0.15, size = 3.3, colour = "grey30") +
  scale_fill_manual(values = c(`TRUE` = color.enfasis,
                               `FALSE` = color.contexto),
                    guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = paste0(genero.principal, " aparece en el ",
                   round(porcentaje.principal), " % de las películas con Metascore"),
    subtitle = paste0("Porcentaje de las ", nrow(peliculas),
                      " películas con Metascore en que aparece cada género
",
                      "(una película puede tener varios géneros)"),
    x = "Películas (%)",
    y = NULL,
    caption = fuente.datos
  ) +
  tema.informe +
  theme(axis.text.x = element_blank(), panel.grid.major.x = element_blank())


#Diferencias entre crítica (Metascore) y público (IMDb) por género. El color
#se intensifica con la diferencia en cada sentido (naranja: crítica; azul:
#público).

datos.critica <- resultados.generos %>%
  mutate(
    genero = reorder(genero, diferencia.critica),
    intensidad = if_else(diferencia.critica >= 0,
                         diferencia.critica / max(diferencia.critica),
                         diferencia.critica / abs(min(diferencia.critica)))
  )

genero.publico <- as.character(datos.critica$genero[which.max(datos.critica$diferencia.critica)])
genero.critica <- as.character(datos.critica$genero[which.min(datos.critica$diferencia.critica)])
limite.critica <- max(abs(datos.critica$diferencia.critica)) * 1.25

grafico.diferencia.critica <- datos.critica %>%
  ggplot(aes(x = diferencia.critica, y = genero, fill = intensidad)) +
  geom_col(width = 0.75) +
  geom_vline(xintercept = 0, colour = "grey30") +
  geom_text(
    aes(label = coma(abs(diferencia.critica)),
        hjust = if_else(diferencia.critica >= 0, -0.15, 1.15)),
    size = 3, colour = "grey30"
  ) +
  annotate("text", x = -limite.critica * 0.98, y = nrow(datos.critica) + 1.2,
           hjust = 0, size = 3.4, fontface = "bold", colour = "#B5651D",
           label = "← La crítica califica más alto") +
  annotate("text", x = limite.critica * 0.98, y = nrow(datos.critica) + 1.2,
           hjust = 1, size = 3.4, fontface = "bold", colour = color.enfasis,
           label = "El público califica más alto →") +
  scale_fill_gradient2(low = "#E08E2B", mid = "grey85", high = color.enfasis,
                       midpoint = 0, limits = c(-1, 1), guide = "none") +
  scale_x_continuous(limits = c(-limite.critica, limite.critica),
                     labels = function(x) coma(abs(x), 1)) +
  scale_y_discrete(expand = expansion(add = c(0.6, 2))) +
  coord_cartesian(clip = "off") +
  labs(
    title = paste0("El público supera más a la crítica en ", genero.publico,
                   "; la crítica, en ", genero.critica),
    subtitle = "Diferencia entre el promedio IMDb y el Metascore llevado a escala 0 a 10 (puntos)",
    x = "Diferencia de promedios (puntos)",
    y = NULL,
    caption = fuente.datos
  ) +
  tema.informe


##Gráficos de protagonistas y directores: -----

#Arma una figura con tres paneles (público, crítica e ingresos ajustados) con
#las cinco primeras personas de cada ranking. Las líneas parten del promedio
#general, que es el valor hacia el que la media bayesiana acerca a cada persona.

paneles.ranking <- c("Público", "Crítica", "Ingresos")

grafico.ranking <- function(datos, titulo){

  promedios <- tibble(
    panel = paneles.ranking,
    base = c(media.general.imdb, media.general.metascore,
             media.general.ingresos / 1e6)
  )

  datos.panel <- bind_rows(
    datos %>%
      arrange(desc(imdb.ajustado)) %>%
      head(5) %>%
      transmute(persona, n, valor = imdb.ajustado,
                etiqueta = coma(valor), panel = paneles.ranking[1]),
    datos %>%
      arrange(desc(metascore.ajustado)) %>%
      head(5) %>%
      transmute(persona, n, valor = metascore.ajustado,
                etiqueta = coma(valor), panel = paneles.ranking[2]),
    datos %>%
      arrange(desc(ingresos.ajustados)) %>%
      head(5) %>%
      transmute(persona, n, valor = ingresos.ajustados / 1e6,
                etiqueta = coma(valor, 0), panel = paneles.ranking[3])
  ) %>%
    left_join(promedios, by = "panel") %>%
    group_by(panel) %>%
    mutate(destacado = valor == max(valor)) %>%
    ungroup() %>%
    mutate(panel = factor(panel, levels = paneles.ranking),
           nombre = reorder_within(paste0(persona, " (", n, ")"), valor, panel))

  datos.panel %>%
    ggplot(aes(x = valor, y = nombre, colour = destacado)) +
    geom_vline(aes(xintercept = base), linetype = "dashed", colour = "grey50") +
    geom_segment(aes(x = base, xend = valor, yend = nombre), linewidth = 0.9) +
    geom_point(size = 2.3) +
    geom_text(aes(label = etiqueta), hjust = -0.3, size = 2.6, colour = "grey30") +
    facet_wrap(~ panel, scales = "free", ncol = 3) +
    scale_y_reordered() +
    scale_x_continuous(expand = expansion(mult = c(0.05, 0.4)), n.breaks = 3) +
    scale_colour_manual(values = c(`TRUE` = color.enfasis,
                                   `FALSE` = color.contexto),
                        guide = "none") +
    labs(
      title = titulo,
      subtitle = paste0("Promedios ajustados: público (IMDb), crítica (Metascore en escala 0 a 10) ",
                        "e ingresos (millones US$).
Entre paréntesis, número de películas; ",
                        "la línea punteada marca el promedio general"),
      x = NULL,
      y = NULL,
      caption = fuente.datos
    ) +
    tema.informe +
    theme(axis.text = element_text(size = 7.5),
          strip.text = element_text(size = 8.5),
          plot.subtitle = element_text(size = 8.5))

}

#Ambas tablas usan la columna persona para el nombre:
interpretes.grafico <- interpretes.ranking %>% rename(persona = interprete)
directores.grafico <- directores.ranking %>% rename(persona = director)

grafico.interpretes <- grafico.ranking(
  interpretes.grafico,
  "La crítica premia a estrellas del cine clásico, como Humphrey Bogart"
)

grafico.directores <- grafico.ranking(
  directores.grafico,
  "La crítica premia a directores clásicos, como Hitchcock; el público, a Nolan"
)
