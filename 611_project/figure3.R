library(tidyverse)
library(scales)
library(ggpubr)


pokemon=read.csv("All_Pokemon.csv")


pokemon = pokemon %>%
  mutate(Generation = factor(Generation),Type.2 = replace_na(Type.2, "No Secondary Type"))

stat_names = c("HP", 
               "Attack",
               "Defense",
               "Speed",
               "Sp. Def", 
               "Sp. Atk")

type_colors = c("Normal" = "#A8A878",
                "Fire" = "#F08030", 
                "Water" = "#6890F0",
                "Electric" = "#F8D030",
                "Grass" = "#78C850",
                "Ice" =  "#98D8D8",
                "Fighting" = "#C03028",
                "Poison" = "#A040A0",
                "Ground" = "#E0C068",
                "Flying" = "#A890F0", 
                "Psychic" = "#F85888",
                "Bug" = "#A8B820",
                "Rock" = "#B8A038",
                "Ghost" = "#705898",
                "Dragon" = "#7038F8",
                "Dark" = "#705848",
                "Steel" = "#B8B8D0",
                "Fairy" = "#EE99AC",
                "No Secondary Type" = "grey")

stat_data = pokemon %>%
  group_by(Type.1) %>%
  summarise(
    HP = mean(HP, na.rm = TRUE),
    Attack = mean(Att, na.rm = TRUE),
    Defense = mean(Def, na.rm = TRUE),
    Speed = mean(Spe, na.rm = TRUE),
    `Sp. Def` = mean(Spd, na.rm = TRUE),
    `Sp. Atk` = mean(Spa, na.rm = TRUE)) %>%
  arrange(match(Type.1, names(type_colors)))


stat_plots = lapply(
  seq_len(nrow(stat_data)),
  function(i) {
    
    pokemon_type = stat_data$Type.1[i]
    
    poke_df = data.frame(
      stat = stat_names,
      value = as.numeric(stat_data[i, stat_names]),
      max_val = 255
    )
    
    n_stats = nrow(poke_df)
    
    poke_df = poke_df %>%
      mutate(angle = pi/2 - (row_number() - 1) * (2*pi/n_stats),
             x = value * cos(angle),
             y = value * sin(angle),
             x_max = max_val * cos(angle),
             y_max = max_val * sin(angle),
             label_x = 295 * cos(angle),
             label_y = 295 * sin(angle),
             label_text = paste0(
               stat, "\n",
               round(value, 1)
             )
      )
    
    plot_color = unname(type_colors[pokemon_type])
    ggplot() +
      geom_polygon(data = poke_df,
                   aes(x = x_max, y = y_max),
                   fill = "grey95",
                   color = "grey50",
                   alpha = 0.4) +
      geom_segment(data = poke_df,
                   aes(x = 0, y = 0, xend = x_max, yend = y_max),
                   color = "grey80") +
      geom_polygon(data = poke_df,
                   aes(x = x, y = y),
                   fill = plot_color,
                   color = plot_color,
                   linewidth = .1,
                   alpha = 0.5) +
      geom_text(data = poke_df, 
                aes(x = label_x,y = label_y, label = label_text),
                fontface = "bold",
                size = 2.8) +
      coord_fixed(xlim = c(-350, 350),ylim = c(-350, 350)) +
      theme_void() +
      labs(
        title = pokemon_type
      ) +
      theme(plot.title = element_text( hjust = 0.5,
                            face = "bold",
                             size = 12
        )
      )
  }
)

p_type_stats_1 = ggarrange(plotlist = stat_plots[1:9],
                          ncol = 3,
                          nrow = 3
                            )

p_type_stats_2 = ggarrange(plotlist = stat_plots[10:18],
                            ncol = 3,
                              nrow = 3
                            )

p_type_stats_1 = annotate_figure(
  p_type_stats_1,
  top = text_grob(
    "Average Pokémon Base Stats by Primary Type",
    face = "bold",
    size = 17
  )
)

p_type_stats_2 = annotate_figure(p_type_stats_2, top = text_grob(" ",
                                                                face = "bold",
                                                                size = 17)
)




figure_types = ggarrange(p_type_stats_1, p_type_stats_2,
  ncol = 1,
  nrow = 2,
  heights = c(1, 1),
  align = "v")

ggsave(filename = "figure3.png", plot = figure_types, path = "output", width = 10, height = 15, units = "in",
  dpi = 300)