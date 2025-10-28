library(readr)
library(dplyr)
library(ggplot2)


ev_month <- read_csv("ev_no_per_maaned.csv", show_col_types = FALSE)


p_month <- ev_month %>%
  ggplot(aes(x = yearmonth)) +
  # Månedstallene
  geom_line(aes(y = andel_ev_pct, color = "Månedstall"), linewidth = 0.9) +
  geom_point(aes(y = andel_ev_pct, color = "Månedstall"), size = 1.4) +
  # Glidende trend (rød linje)
  geom_smooth(aes(y = andel_ev_pct, color = "Trend"), method = "loess", se = FALSE, linewidth = 1.2) +
  
  labs(
    title = "Andel nye elektriske biler i Norge (2012−2024)",
    x = "Måned",
    y = "Prosent (%)",
    caption = "Kilde: SSB, tabell 14020. Egne bearbeidelser."
  ) +
  
  scale_color_manual(
    name = "",
    values = c("Månedstall" = "#4a5568", "Trend" = "#ef4444")
  ) +
  
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 10)) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "top",
    legend.text = element_text(size = 11),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "gray30"),
    axis.title.x = element_text(margin = margin(t = 8)),
    axis.title.y = element_text(margin = margin(r = 8)),
    plot.caption = element_text(color = "gray40"),
    plot.margin = margin(10, 20, 10, 10)
  )

p_month