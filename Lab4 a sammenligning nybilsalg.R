library(readr)
library(dplyr)
library(ggplot2)

ev <- read_csv("ev_info.csv")
land <- c("Norway", "Sweden", "United Kingdom", "United States", "China", "World")

ev_cmp <- ev %>%
  filter(Entity %in% land, Year >= 2012, Year <= 2024)

p1 <- ggplot(ev_cmp, aes(x = Year, y = ev_share_sold, group = Entity, color = Entity)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  geom_line(data = subset(ev_cmp, Entity == "Norway"), linewidth = 1.6) +
  geom_point(data = subset(ev_cmp, Entity == "Norway"), size = 2.4) +
  # % 2024
  geom_text(
    data = subset(ev_cmp, Year == 2024),
    aes(label = round(ev_share_sold, 0)),
    nudge_x = 0.25, vjust = -0.4, size = 3, show.legend = FALSE
  ) +
  labs(
    title = "Sammenligning av andel nybilsalg mellom land",
    x = "År", y = "Prosent (%)",
    caption = "Kilde: ev_info.csv"
  ) +
  labs(color = NULL) +
  scale_x_continuous(breaks = seq(2012, 2024, 1)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 10)) +
  coord_cartesian(clip = "off", xlim = c(2012, 2025)) + 
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "top",
    plot.title = element_text(face = "bold")
  )
p1
