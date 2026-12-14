# Recreates the "OGA staff and rules officials were helpful and easy to reach"
# chart from the deck, with every count label sitting ABOVE its bar.
library(tidyverse)

counts <- tibble(
  response = c("Strongly Disagree", "Disagree", "Neutral", "Agree", "Strongly Agree", "N/A"),
  n        = c(1, 2, 6, 25, 47, 5)
) %>%
  mutate(response = factor(response, levels = response))   # keep this order

teal <- "#006061"   # sampled from the original chart

p <- ggplot(counts, aes(x = response, y = n)) +
  geom_col(fill = teal, width = 0.5) +
  geom_text(aes(label = n), vjust = -0.9, size = 3.6, fontface = "bold", colour = "#333333") +
  scale_y_continuous(limits = c(0, 50), breaks = seq(0, 50, 10), expand = c(0, 0)) +
  labs(title = "OGA staff and rules officials were helpful and easy to reach.",
       subtitle = "(Count) Survey responses",
       x = "OGA staff and volunteers were helpful and easy to reach.", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(colour = "#333333", size = 15, margin = margin(b = 14)),
        plot.subtitle = element_text(colour = "#333333", face = "bold", size = 10.5, margin = margin(b = 8)),
        plot.title.position = "plot",
        axis.title.x = element_text(colour = "#333333", size = 10.5, margin = margin(t = 8)),
        axis.text = element_text(colour = "#333333", size = 10),
        axis.line.x = element_line(colour = "#333333", linewidth = 0.4),
        panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.y = element_line(colour = "#D9D9D9", linewidth = 0.4),
        plot.background = element_rect(fill = "white", colour = NA),
        plot.margin = margin(8, 12, 8, 8)) +
  coord_cartesian(clip = "off")

# Same proportions as the other chart images in the deck (1136 x 477), at 2x resolution
ggsave("output/charts/staff_helpful_labels_on_top.png", p,
       width = 1136 / 200 * 2, height = 477 / 200 * 2, dpi = 200)
