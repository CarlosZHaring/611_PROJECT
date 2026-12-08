library(tidyverse)
library(scales)
library(ggpubr)
pokemon=read.csv("All_Pokemon.csv")
pokemon = pokemon %>%
  mutate(Generation = factor(Generation),Type.2 = replace_na(Type.2, "No Secondary Type"))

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

primary_rank = pokemon %>%
  group_by(Generation, Type = Type.1) %>%
  summarise(Count = n(), .groups = "drop") %>%
  group_by(Generation) %>%
  arrange(desc(Count), Type, .by_group = TRUE) %>%
  mutate(Rank = row_number()) %>%
  ungroup()

primary_rank$Generation = factor( primary_rank$Generation,
                                  levels = sort(unique(primary_rank$Generation)))

p1 = ggplot(primary_rank,
            aes(x = Generation,
                y = Rank,
                group = Type,
                color = Type
            )
) + geom_line(linewidth = 0.8, alpha = 0.8) + 
  geom_label(aes(label = Type, fill = Type),
             color = "black",
             size = 4,
             label.size = 0.5,
             label.padding = unit(0.25, "lines"),
             show.legend = FALSE
  ) +
  scale_color_manual(values = type_colors) +
  scale_fill_manual(values = type_colors) +
  scale_y_reverse(
    breaks = 1:18,
    limits = c(17.5, 0.5)
  ) +
  labs(
    title = "Primary Pokémon Types Ranked by Generation",
    x = "Generation",
    y = "Frequency Rank"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 13
    ),
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 11),
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )




secondary_rank = pokemon %>%
  filter(
    !is.na(Type.2),
    trimws(Type.2) != "",
    Type.2 != "No Secondary Type"
  ) %>%
  group_by(Generation, Type = Type.2) %>%
  summarise(Count = n(), .groups = "drop") %>%
  group_by(Generation) %>%
  arrange(desc(Count), Type, .by_group = TRUE) %>%
  mutate(Rank = row_number()) %>%
  ungroup()

secondary_rank$Generation = factor(
  secondary_rank$Generation,
  levels = sort(unique(secondary_rank$Generation))
)

p2 = ggplot(
  secondary_rank,
  aes(
    x = Generation,
    y = Rank,
    group = Type,
    color = Type
  )
) +
  geom_line(linewidth = 0.8, alpha = 0.8) +
  geom_label(
    aes(label = Type, fill = Type),
    color = "black",
    size = 4,
    label.size = 0.5,
    label.padding = unit(0.25, "lines"),
    show.legend = FALSE
  ) +
  scale_color_manual(values = type_colors) +
  scale_fill_manual(values = type_colors) +
  scale_y_reverse(
    breaks = 1:18,
    limits = c(17.5, 0.5)
  ) +
  labs(
    title = "Secondary Pokémon Types Ranked by Generation",
    x = "Generation",
    y = "Frequency Rank"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 13
    ),
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 11),
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )

Type.2 = pokemon %>%
  group_by(Generation) %>%
  summarise(
    Mean_BST = mean(BST, na.rm = TRUE),
    SD_BST = sd(BST, na.rm = TRUE),
    .groups = "drop"
  )
figure_types = ggarrange(
  p1, p2,
  ncol = 1,
  nrow = 2,
  heights = c(1, 1),
  align = "v"
)

figure_types = annotate_figure(
  figure_types,
  top = text_grob(
    "Ranking of Pokémon Types Across Generations",
    face = "bold",
    size = 16
  )
)
ggsave(filename = "figure1.png", plot = figure_types, path = "output", width = 8, 
       height = 12, units = "in", dpi = 300)