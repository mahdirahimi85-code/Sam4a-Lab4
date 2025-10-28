library(readr)   
library(dplyr)   
library(ggplot2)

# Henter data
ev <- read_csv("ev_info.csv")

# Filtrer Norge 2012–2024
ev_no <- ev[ev$Entity == "Norway" & ev$Year >= 2012 & ev$Year <= 2024, ]

# Søyler = andel EV av nybilsalg, linje = andel EV i bilparken
stolpe.d <- ev_no %>%
  ggplot(aes(x = as.factor(Year))) +
  # Søylene nybilsalget
  geom_bar(
    aes(y = ev_share_sold, fill = "Nybilsalg"),
    stat = "identity", color = "black", width = 0.82
  ) +
  # Tall på toppen av søylene
  geom_text(
    aes(y = ev_share_sold, label = round(ev_share_sold, 0)),
    vjust = -0.4, size = 3.5
  ) +
  # Linje + punkter bilparken
  geom_line(
    aes(y = ev_share_stocks, color = "Bilparken", group = 1),
    linewidth = 1
  ) +
  geom_point(
    aes(y = ev_share_stocks, color = "Bilparken"),
    size = 2
  ) +
  geom_text(
    aes(y = ev_share_stocks, label = round(ev_share_stocks, 1)),
    vjust = -1, color = "#ef4444", size = 3.3
  ) +
  # Titler og akser
  labs(
    title    = "Elektriske biler i Norge (2012–2024)",
    subtitle = "Søyler: Nybilsalget • Linje: Bilparken",
    x = "År",
    y = "Prosent (%)",
    caption  = "Kilde: ev_info.csv"
  ) +
  scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 10)) +
  scale_fill_manual(name = "", values = c("Nybilsalg" = "#4a5568")) +
  scale_color_manual(name = "", values = c("Bilparken" = "#ef4444")) +
  # formatering
  coord_cartesian(ylim = c(0, 105), clip = "off") +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "gray30"),
    axis.title.x = element_text(margin = margin(t = 8)),
    axis.title.y = element_text(margin = margin(r = 8)),
    plot.caption = element_text(color = "gray40"),
    plot.margin = margin(10, 20, 10, 10),
    legend.position = "top"
  )
stolpe.d
ev_no