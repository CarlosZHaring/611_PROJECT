library(tidyverse)
library(scales)
library(ggpubr)
pokemon=read.csv("All_Pokemon.csv")
pokemon = pokemon %>%
  mutate(Generation = factor(Generation),Type.2 = replace_na(Type.2, "No Secondary Type"))


stat_data = pokemon %>%
  group_by(Generation) %>%
  summarise( HP = mean(HP, na.rm = TRUE),
             Attack = mean(Att, na.rm = TRUE),
             Defense = mean(Def, na.rm = TRUE),
             Speed = mean(Spe, na.rm = TRUE),
             `Sp. Def` = mean(Spd, na.rm = TRUE),
             `Sp. Atk` = mean(Spa, na.rm = TRUE))

hex_function = function(radius, n = 6) {
  angles = pi / 2 - ( 0:(n-1) ) * (2 * pi / n)
  data.frame( x = radius * cos(angles), 
              y = radius * sin(angles), 
              r = radius)
}


stat_names = c("HP", 
               "Attack",
               "Defense",
               "Speed",
               "Sp. Def", 
               "Sp. Atk")

plot_color = "grey"
stat_plots = lapply(seq_len(nrow(stat_data)), function(i) {
  
  g = stat_data$Generation[i]
  poke_df = data.frame(stat = stat_names,
                       value = as.numeric(stat_data[i, stat_names]),
                       max_val = 255)
  
  n_stats = nrow(poke_df)
  
  poke_df = poke_df %>%
    mutate(angle = pi / 2 - (row_number() - 1) * (2 * pi / n_stats),
           x = value * cos(angle),
           y = value * sin(angle),
           x_max = max_val * cos(angle),
           y_max = max_val * sin(angle),
           label_x = 295 * cos(angle),
           label_y = 295 * sin(angle),
           label_text = paste0(stat, "\n", round(value, 1)))
  
  
  ggplot() +
    geom_polygon(
      data = poke_df,
      aes(x = x_max, 
          y = y_max),
      fill = "grey95",
      color = "grey50",
      alpha = 0.4) +
    geom_segment(data = poke_df,
                 aes(x = 0, y = 0,
                     xend = x_max,
                     yend = y_max),
                 color = "grey80") +
    geom_polygon(data = poke_df,
                 aes(x = x, y = y),
                 fill = plot_color,
                 color = plot_color,
                 linewidth = .1,
                 alpha = 0.5) +
    geom_text(data = poke_df,
              aes(x = label_x, y = label_y, label = label_text),
              fontface = "bold",
              size = 3
    ) +
    coord_fixed(
      xlim = c(-350, 350),
      ylim = c(-350, 350)
    ) +
    theme_void() +
    labs(
      title = paste("Generation", g)
    ) +
    theme(
      plot.title = element_text(
        hjust = 0.5,
        face = "bold",
        size = 12
      ))
})

p_stats = ggarrange(
  plotlist = stat_plots,
  ncol = 3,
  nrow = 3
)

p_stats = annotate_figure(
  p_stats,
  top = text_grob(
    "Average Pokémon Base Stats by Generation",
    face = "bold",
    size = 17
  )
)
ggsave(filename = "figure2.png", plot = p_stats, path = "output")