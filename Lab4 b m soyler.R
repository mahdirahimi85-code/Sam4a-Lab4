library(readr)
library(dplyr)
library(ggplot2)
ev <- read_csv("ev_info.csv")
ev_no <- ev[ev$Entity == "Norway" & ev$Year >= 2012 & ev$Year <= 2024, ]
pd <- position_dodge(width = 0.8)  
stolpe.d <- ev_no %>%
  ggplot(aes(x = as.factor(Year))) +
  # Søyle 1: Nybilsalg
  geom_bar(
    aes(y = ev_share_sold, fill = "Nybilsalg"),
    stat = "identity", color = "black", width = 0.78, position = pd
  ) +
  # Bilparken 
  geom_bar(
    aes(y = ev_share_stocks, fill = "Bilparken"),
    stat = "identity", color = "black", width = 0.78, position = pd
  ) +
  # Etiketter på søylene
  geom_text(
    aes(y = ev_share_sold, label = round(ev_share_sold, 0)),
    position = position_dodge(width = 0.8), vjust = -0.35, size = 3.3
  ) +
  geom_text(
    aes(y = ev_share_stocks, label = round(ev_share_stocks, 1)),
    position = position_dodge(width = 0.8), vjust = -0.35, size = 3.1
  ) +
  labs(
    title    = "Elektriske biler i Norge (2012–2024)",
    subtitle = "Nybilsalg vs. Bilparken",
    x = "År",
    y = "Prosent (%)",
    caption  = "Kilde: ev_info.csv"
  ) +
  scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 10)) +
  scale_fill_manual(
    name = "",
    values = c("Nybilsalg" = "#4a5568", "Bilparken" = "#ef4444")
  ) +
  coord_cartesian(ylim = c(0, 105), clip = "off") +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "gray30"),
    legend.position = "top",
    axis.title.x = element_text(margin = margin(t = 8)),
    axis.title.y = element_text(margin = margin(r = 8)),
    plot.caption = element_text(color = "gray40"),
    plot.margin = margin(10, 20, 10, 10)
  )
stolpe.d