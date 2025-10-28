library(readr)
library(dplyr)
library(ggplot2)

ev <- read_csv("ev_info.csv")

land <- c("Norway", "Sweden", "United Kingdom", "United States", "China", "World")

ev_cmp <- ev %>%
  filter(Entity %in% land, Year >= 2012, Year <= 2024)

p2 <- ggplot(ev_cmp, aes(x = Year, y = ev_share_stocks, group = Entity, color = Entity)) +
  # Linjer og punkter
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  geom_line(data = subset(ev_cmp, Entity == "Norway"), linewidth = 1.6) +
  geom_point(data = subset(ev_cmp, Entity == "Norway"), size = 2.4) +
  
  # % norge for alle år
  geom_text(
    data = subset(ev_cmp, Entity == "Norway"),
    aes(label = round(ev_share_stocks, 1)),
    vjust = -0.6, size = 3, show.legend = FALSE
  ) +
  
  # % kun 2024
  geom_text(
    data = subset(ev_cmp, Year == 2024 & Entity != "Norway"),
    aes(label = round(ev_share_stocks, 1)),
    hjust = -0.2, size = 3, show.legend = FALSE
  ) +
  
  labs(
    title    = "Sammenligning av andel elbiler i bilparken mellom land",
    x = "År",
    y = "Prosent (%)",
    caption  = "Kilde: ev_info.csv"
  ) +
  labs(color = NULL) +
  scale_x_continuous(breaks = seq(2012, 2024, 1)) +
  scale_y_continuous(limits = c(0, 40), breaks = seq(0, 40, 5)) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "top",
    plot.title = element_text(face = "bold")
  )
p2