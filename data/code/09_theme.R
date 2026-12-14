#######################
## 09 FACETS · THEME ##
#######################

librarian::shelf(tidyverse, oenb)

# Load data from OeNB
oenb_toc() |> filter(str_detect(description, "Prices"))
oenb_dataset(id = "6") |> View()

hicp <- oenb_data(id = "6", pos = "VDBPLHVPIG") |> 
  filter(str_count(period) > 4) |> 
  mutate(period = lubridate::ym(period))
wages <- oenb_data(id = "6", pos = "VDBPLTLI16G") |> 
  filter(str_count(period) > 4) |> 
  mutate(period = lubridate::ym(period))
realestate <- oenb_data(id = "6", pos = "VDBPLIMOPATGEZBN") |> 
  filter(str_count(period) > 4) |> 
  mutate(period = lubridate::yq(period))

# Join the datasets and index to 2020
pricedata <- hicp |> select(period, hicp = value) |> 
  full_join(realestate |> select(period, realestate = value), by = "period") |> 
  full_join(wages |> select(period, wages = value), by = "period") |> 
  arrange(period) |> 
  mutate(across(-period, \(x) x / x[period == "2020-01-01"] * 100))

# Alternatively, load prepared data 
#load("09_theme.RData")

pricedata |> 
  pivot_longer(cols = -period, names_to = "series", values_to = "value") |>
  filter(period >= "2020-01-01") |>
  drop_na() |>
  ggplot(aes(x = period, y = value, color = series)) + 
  geom_line(size = 2) +
  geom_point(data = \(d) d |> filter(period == min(period) | period == max(period), .by = series), 
    shape = 21, size = 8, fill = "white", stroke = 1.5) +
  geom_text(data = \(d) d |> filter(period == min(period) | period == max(period), .by = series),
            aes(label = round(value, 0)), 
            size = 4, show.legend = FALSE) +
  facet_wrap(~series, ncol = 3, 
             labeller = as_labeller(c(hicp = "Consumer Prices", 
               realestate = "Real estate prices", 
               wages = "Wages"))) +
  scale_color_manual(name = NULL, 
    values = MetBrewer::met.brewer("Lakota", n = 3)) +
  scale_y_continuous(labels = scales::label_number(suffix = "%")) +
  scale_x_date(expand = c(0.06,0.06)) +
  labs(x = NULL, y = NULL, 
    title = "Prices and wages soared since 2020",
    caption = "Data: OeNB; Figure: @matschnetzer") +
  theme_minimal(base_family = "Barlow Condensed", base_size = 14) +
  theme(plot.background = element_rect(fill = "papayawhip"),
        plot.margin = margin(t = 1, b = 1, l = 1, r = 1, unit = "lines"),
        plot.title.position = "plot",
        plot.title = element_text(size = 20),
        plot.caption = element_text(margin = margin(t = 2, unit = "lines"), size = 10),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_line(linewidth = 0.3, color = "gray90"),
        legend.position = "none",
        axis.text = element_text(color = "black"),
        axis.text.y = element_text(size = 10),
        strip.text = element_text(size = 14))

ggsave("prices.png", width = 10, height = 5, dpi = 320)
