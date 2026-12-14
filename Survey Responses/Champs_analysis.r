library(readxl)
library(tidyverse)
df <- read_excel("/Users/millen/Desktop/OGA Survey Analysis/Survey Responses/Championship Survey Response.xlsx")
meanValueRating<- mean(df$`Overall, considering both the quality and cost, how would you rate the value of the Championship?`)
print(paste("Mean Value Rating:", meanValueRating))
meanfutureparticpation<- mean(df$`How likely are you to participate in a future OGA championship or event?`)
print(paste("Mean Future Participation:", meanfutureparticpation))
print(
  ggplot(df, aes(x = factor(`Overall, considering both the quality and cost, how would you rate the value of the Championship?`))) +
  geom_bar(fill = "#006061", width = 0.5) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            vjust = -0.8, size = 3.5, fontface = "bold", colour = "#333333") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Overall, considering the cost and what you received, how would you rate the value of the Championship?",
       subtitle = "(Count) Survey responses",
       x = "Overall, considering both the quality and cost, how would you rate the value of the Championship?",
       y = NULL) +
  theme_minimal(base_size = 12) +
  theme(plot.title.position = "plot",
        plot.subtitle       = element_text(face = "bold", size = 10),
        panel.grid.major.x  = element_blank(),
        panel.grid.minor    = element_blank(),
        axis.line.x         = element_line(colour = "#333333"),
        plot.background     = element_rect(fill = "white", colour = NA))
)
print(
  ggplot(df, aes(x = factor(`How likely are you to participate in a future OGA championship or event?`))) +
  geom_bar(fill = "#006061", width = 0.5) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            vjust = -0.8, size = 3.5, fontface = "bold", colour = "#333333") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "How likely are you to participate in a future OGA championship or event?",
       subtitle = "(Count) Survey responses",
       x = "How likely are you to participate in a future OGA championship or event?",
       y = NULL) +
  theme_minimal(base_size = 12) +
  theme(plot.title.position = "plot",
        plot.subtitle       = element_text(face = "bold", size = 10),
        panel.grid.major.x  = element_blank(),
        panel.grid.minor    = element_blank(),
        axis.line.x         = element_line(colour = "#333333"),
        plot.background     = element_rect(fill = "white", colour = NA))
)
print(ggplot(df, aes(x = factor('Overall, how satisfied were you with the Championship?'))) +
  geom_bar(fill = "#006061", width = 0.5) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            vjust = -0.8, size = 3.5, fontface = "bold", colour = "#333333") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Overall, how satisfied were you with the Championship?",
       subtitle = "(Count) Survey responses",
       x = "Overall, how satisfied were you with the Championship?",
       y = NULL) +
  theme_minimal(base_size = 12) +
  theme(plot.title.position = "plot",
        plot.subtitle       = element_text(face = "bold", size = 10),
        panel.grid.major.x  = element_blank(),
        panel.grid.minor    = element_blank(),
        axis.line.x         = element_line(colour = "#333333"),
        plot.background     = element_rect(fill = "white", colour = NA)))

print(ggplot(df, aes(x = factor('I received clear ,accurate information before the event (tee times, format, logistics).'))) +
  geom_bar(fill = "#006061", width = 0.5) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            vjust = -0.8, size = 3.5, fontface = "bold", colour = "#333333") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "I received clear ,accurate information before the event (tee times, format, logistics).",
       subtitle = "(Count) Survey responses",
       x = "I received clear ,accurate information before the event (tee times, format, logistics).",
       y = NULL) +
  theme_minimal(base_size = 12) +
  theme(plot.title.position = "plot",
        plot.subtitle       = element_text(face = "bold", size = 10),
        panel.grid.major.x  = element_blank(),
        panel.grid.minor    = element_blank(),
        axis.line.x         = element_line(colour = "#333333"),
        plot.background     = element_rect(fill = "white", colour = NA)))