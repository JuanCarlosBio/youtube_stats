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

total %>%
  ggplot(aes(fecha, visualizaciones)) +
  geom_area(fill = "skyblue", alpha = 0.25) +
  geom_line(linewidth = 1.5, color = "blue") +
  geom_point(pch = 21, size = 3, fill = "skyblue") +
  geom_label(aes(y = visualizaciones + max(visualizaciones)*.1, 
                label = maximas_viz),
            na.rm = TRUE, fill = "skyblue", fontface="bold") +
  labs(
    title = "Visualizaciones de <i><span style='color: blue'>@BioFrikadas</span></i>",
    x = "<i>Fecha</i>",
    y = "<i>Nº de Visualizaciones</i>",
    caption = paste0("*Día con más visualzaziones del canal (", 
                     (total %>% filter(visualizaciones == max(visualizaciones)))$fecha, 
                     "): ",
                     max(total$visualizaciones), " de visualizaciones ",
                     "<br>Última actualización ", today(), ")",
                     "<br>visita el canal en: <span style='color: blue'>youtube.com/@BioFrikadas</span>")
  ) +
  scale_y_continuous(expand = expansion(0),
                     limits = c(0, 
                                max(total$visualizaciones) + 
                                  max(total$visualizaciones)*.2)
                     ) +
  theme_classic() +
  theme(
    plot.title = element_markdown(face = "bold", hjust = .5, size = 16),
    axis.title = element_markdown(face = "bold", size = 14),
    plot.caption = element_markdown(face = "italic", hjust = 0, size = 10)
  ) -> grafico_total_viz;grafico_total_viz


                 