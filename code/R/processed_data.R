library(tidyverse)
library(stringi)
library(ggtext)
library(glue)

chart <- read_csv("data/raw/Chart data.csv") %>%
  rename_with(~ .x %>%
                str_to_lower() %>%
                str_replace_all(" ", "_") %>%
                stri_trans_general("Latin-ASCII")
  )

table <- read_csv("data/raw/Table data.csv") %>%
  rename_with(~ .x %>%
                str_to_lower() %>%
                str_replace_all(" ", "_") %>%
                stri_trans_general("Latin-ASCII")
  )

total <- read_csv("data/raw/Totals.csv") %>%
  rename_with(~ .x %>%
                str_to_lower() %>%
                str_replace_all(" ", "_") %>%
                stri_trans_general("Latin-ASCII")
  ) %>%
  mutate(
    viz_char = as.character(visualizaciones),
    maximas_viz = case_when(
      viz_char == as.character(max(visualizaciones)) ~ paste0(viz_char, "*")
      )
    ) %>%
  select(-viz_char)

# Tabla con las estadísticas totales del canal:
table %>%
  filter(contenido == "Total") %>%
  select(-contenido, -titulo_del_video, -hora_de_publicacion_del_video, -duracion) %>%
  gt() %>% 
  tab_header(title = md("**ESTADÍSTICAS TOTALES DEL CANAL**")) %>%
  cols_align("center") %>%
  cols_label(
    visualizaciones = md("**Visualizaciones**"),
    `tiempo_de_visualizacion_(horas)` = md("**T Visualización (h)**"),
    suscriptores = md("**Suscriptores**"),
    impresiones = md("**impresiones**"),
    `porcentaje_de_clics_de_las_impresiones_(%)` = md("**% Clics Impresiones**")
  ) %>%
  tab_footnote(md(glue("**Última actualización de la tabla el {today()}**")))
  
# Top 5 Vídeos con más visualizaciones:
top5_videos <- table %>%
  filter(contenido != "Total") %>%
  select(titulo_del_video, visualizaciones) %>%
  arrange(desc(visualizaciones)) %>%
  mutate(
    n_video = 1:nrow(.),
    top_video = glue("Top {n_video}"),
    titulo_del_video = str_remove_all(titulo_del_video, pattern = "\\s*#.*$"),
    titulo_del_video = str_remove_all(titulo_del_video, pattern = "[\U0001F300-\U0001FAFF\U00002700-\U000027BF]"),
    titulo_del_video = str_trim(titulo_del_video)    
  ) %>%
  filter(n_video <= 5) %>%
  select(top_video, titulo_del_video, visualizaciones) 

top5_videos %>%
  ggplot(aes(visualizaciones, 
             reorder(top_video, visualizaciones),
             fill = top_video)) +
  geom_col(color = "black", size = 1,show.legend = FALSE) +
  geom_label(aes(visualizaciones, 
             reorder(top_video, visualizaciones),
             label = visualizaciones),
             show.legend = FALSE) +
  labs(
    title = "TOP 5 Vídeos del canal",
    y = "Vídeos",
    x = "Visualizaciones",
    caption = paste0(glue("**Títulos del Top 5 de vídeos del canal** (última actualización el {today()}):<br>"),
                     glue("***<span style = 'color: gold'>{top5_videos$top_video[1]}</span>** {top5_videos$titulo_del_video[1]}*"), "<br>",
                     glue("***<span style = 'color: darkgray'>{top5_videos$top_video[2]}</span>** {top5_videos$titulo_del_video[2]}*"), "<br>",
                     glue("***<span style = 'color: #bf8970'>{top5_videos$top_video[3]}</span>** {top5_videos$titulo_del_video[3]}*"), "<br>",
                     glue("***{top5_videos$top_video[4]}** {top5_videos$titulo_del_video[4]}*"), "<br>",
                     glue("***{top5_videos$top_video[5]}** {top5_videos$titulo_del_video[5]}*"))
  ) +
  scale_fill_manual(breaks = c("Top 1","Top 2","Top 3","Top 4","Top 5"),
                    values = c("gold", "#e3e4e5", "#bf8970", "white", "white")) +
  theme_minimal() +
  theme(
    plot.background = element_rect(fill = "white"),
    plot.title = element_text(size = 16, hjust = .5, face = "bold"),
    axis.title = element_text(size = 14, face = "bold"),
    axis.text = element_text(size = 12, color = "black"), 
    plot.caption = element_markdown(hjust = 0),
  )

                 
