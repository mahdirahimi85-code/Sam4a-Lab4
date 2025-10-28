# Henter pakker
library(readr) #CSV
library(dplyr)
library(ggplot2)
#Henter data fra ev_info.csv
ev <- read_csv("ev_info.csv")
# Filtrerer til Norge og perioden 2012-2024 med logisk test
ev_no <- ev [ev$Entity == "Norway" & ev$Year >= 2012 & ev$Year <= 2024,]
ev_no
stolpe.d <- ev_no %>%
  ggplot() +
  geom_bar(aes(x = as.factor(Year), y = ev_share_sold), stat = "identity", fill ="#4a5568", color = "black", width = 0.82
           ) +
  #% på toppen av hver søyle
  geom_text(
    aes(x = as.factor(Year), y = ev_share_sold,
        label = round(ev_share_sold, 0)),
    vjust = -0.4, size = 3.5
  ) +
  # Akser, tittel, undertitttel og Kilde
  labs(
    title = "Andel nye elektriske biler i Norge (2012-2024)",
    subtitle ="Prosent av nybilsalget per år",
    x = "År",
    y = "Andel ev-salg",
    caption = "Kilde: ev_info.csv"
  ) +
  # Legger til rutelinjer horisontalt
  scale_y_continuous(limits = c(0,105), breaks = seq(0, 100, 10)) +
  coord_cartesian(ylim = c(0,105), clip = "off")+
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face ="bold"),
    plot.subtitle = element_text(color = "gray30"),
    axis.title.x = element_text(margin = margin(t = 8)),
    axis.title.y = element_text(margin = margin(r = 8)),
    plot.caption = element_text(color = "gray40"),
    plot.margin = margin(10, 20, 10, 10)
  )
stolpe.d