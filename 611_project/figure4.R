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


weakness_data = pokemon %>%
  pivot_longer(cols = starts_with("Against"),
               names_to = "Against", values_to = "Effectiveness" ) %>%
  mutate( Type = str_extract(Against, "\\S+$"),
          Effectiveness = as.numeric(Effectiveness),
          Catch.Rate = as.numeric(Catch.Rate)) %>%
  filter(!is.na(Effectiveness))

unweighted_data = weakness_data %>%
  group_by(Type) %>%
  summarise(
    Mean = mean(Effectiveness, na.rm = TRUE),
    Se = sd(Effectiveness, na.rm = TRUE)/sqrt(n()))

weighted_data = weakness_data %>%
  filter(
    !is.na(Catch.Rate),
    Catch.Rate > 0
  ) %>%
  group_by(Type) %>%
  summarise(
    Mean = weighted.mean(
      Effectiveness,
      Catch.Rate,
      na.rm = TRUE
    ),
    Se = sqrt(
      sum(
        Catch.Rate * (Effectiveness -weighted.mean(Effectiveness, Catch.Rate))^2) / 
        sum(Catch.Rate)/(sum(Effectiveness)^2/sum(Effectiveness^2))
    )
  )
unweighted_data$Type = str_remove(unweighted_data$Type,pattern = "^Against.")
weighted_data$Type = str_remove(unweighted_data$Type,pattern = "^Against.")

type_order = unweighted_data %>%
  arrange(desc(Mean)) %>%
  pull(Type)


unweighted_data = unweighted_data %>%
  mutate(Type = factor(Type, levels = type_order))

weighted_data = weighted_data %>%
  mutate(Type = factor(Type, levels = type_order))



p_unweighted = ggplot(unweighted_data,
                      aes(x = Type, y = Mean, fill = Type)) +
  geom_col(width = 0.7) +
  geom_errorbar(aes(ymin = Mean - Se, ymax = Mean + Se),
                width = 0.2, linewidth = 0.6) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "black",
    linewidth = 0.6
  ) +
  scale_fill_manual(values = type_colors) +
  labs(
    title = "Unweighted Pokémon Weakness",
    subtitle = "Mean effectiveness and SD",
    x = "Type",
    y = "Mean effectiveness against"
  ) +
  theme_classic() +
  theme(plot.title = element_text(
    face = "bold",
    size = 13,
    hjust = 0.5 ),
    plot.subtitle = element_text(
      size = 10,
      hjust = 0.5),
    axis.text.x = element_text(angle = 40,
                               hjust = 1,
                               size = 9),
    axis.title = element_text(size = 10),
    legend.position = "none")

p_weighted = ggplot(
  weighted_data,
  aes(x = Type, y = Mean, fill = Type)) +
  geom_col(width = 0.7) +
  geom_errorbar( aes(ymin = Mean - Se, ymax = Mean + Se),
                 width = 0.2, linewidth = 0.6) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "black",
             linewidth = 0.6) +
  scale_fill_manual(values = type_colors) +
  labs(title = "Catch-Rate-Weighted Pokémon Weakness",
       subtitle = "Weighted mean effectiveness and weighted SD",
       x = "Type", y = "Weighted mean effectiveness against") +
  theme_classic() +
  theme(plot.title = element_text(face = "bold",
                                  size = 13,
                                  hjust = 0.5
  ),
  plot.subtitle = element_text(size = 10,
                               hjust = 0.5
  ),
  axis.text.x = element_text(
    angle = 40,
    hjust = 1,
    size = 9
  ),
  axis.title = element_text(size = 10),
  legend.position = "none")

figure_weakness = ggarrange(p_unweighted,
                            p_weighted,
                            ncol = 2, nrow = 1,
                            align = "hv",
                            widths = c(1, 1)
)

figure_weakness = annotate_figure(figure_weakness, top = text_grob("Pokémon Type Weakness Analysis",
                                                       face = "bold",
                                                       size = 16
)
)
ggsave(filename = "figure4.png", plot = figure_weakness, path = "output", width = 12, 
       height = 6, units = "in", dpi = 300)