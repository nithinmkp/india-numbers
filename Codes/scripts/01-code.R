# Set -up ----
## Packages ----
if (!require(pacman)) {
  install.packages("pacman")
}
pacman::p_load(
  tidyverse,
  here,
  janitor,
  patchwork,
  ggiraph,
  sf,
  nanoparquet,
  readxl,
  naniar,
  plotly,
  ggthemes,
  gghighlight,
  camcorder,
  sysfonts,
  showtext,
  ggtext
)

## Paths ----
data_path <- here("data")
raw_data <- here(data_path, "raw")
shape <- here("shape_files")

## Other Settings ----
sysfonts::font_add_google(name = "Open Sans", family = "open-sans")
showtext::showtext_auto()
font <- "Gudea"
font_add_google(family = font, font, db_cache = TRUE)
font_add_google("Newsreader", "newsreader")
font_add_google("Neuton", "neuton")
showtext_auto()

# Load Data ----
data <- read_excel(here(raw_data, "4.01.xlsx"), skip = 3) |>
  clean_names()

# Clean
heatwave <- data |>
  relocate(state_u_ts) |>
  select(-c(2:3)) |>
  rename_with(~ str_remove(., "^x"), starts_with("x")) |>
  replace_with_na_all(condition = ~ .x == "-") |>
  mutate(across(-1, as.numeric)) |>
  mutate(across(where(is.numeric), ~ ceiling(.x))) |>
  rename(state = state_u_ts)


#write_parquet(heatwave, here(data_path, "cleaned", "heatwave.parquet"))
# Pivot the data
heatwave_pivot <- heatwave |>
  pivot_longer(
    cols = -state,
    names_to = "year",
    values_to = "heatwave_days"
  ) |>
  mutate(year = as.Date(paste0(year, "-12-01"))) |>
  filter(!is.na(state)) |>
  mutate(state = stringr::str_squish(stringr::str_to_title(state)))


heatwave_pivot_no_na <- heatwave_pivot |>
  drop_na() |>
  filter(state != "Himachal Pradesh")

removed_states <- setdiff(
  unique(heatwave_pivot$state),
  unique(heatwave_pivot_no_na$state)
)

format_list <- function(vec) {
  n <- length(vec)
  if (n == 1) {
    return(vec)
  }
  if (n == 2) {
    return(paste(vec, collapse = " and "))
  }
  paste(paste(vec[1:(n - 1)], collapse = ", "), "and", vec[n])
}


name_correction <- tibble::tibble(
  map_state = c(
    "Tamilnadu",
    "Chhattishgarh",
    "Telengana",
    "Daman and Diu and Dadra and Nagar Haveli"
  ),
  corrected_state = c(
    "Tamil Nadu",
    "Chhattisgarh",
    "Telangana",
    NA
  )
)
# Download India state map (you may want to use gadm or a local shapefile instead)
india_states <- st_read(here(shape, "India_State_Boundary.shp")) |>
  clean_names() |>
  rename(state = state_name) |>
  distinct(state, .keep_all = TRUE) |>
  left_join(name_correction, by = c("state" = "map_state")) |>
  mutate(state = coalesce(corrected_state, state)) |>
  select(-corrected_state)


# Join with most recent year of heatwave data
latest_year <- max(heatwave_pivot$year, na.rm = TRUE)
map_data <- heatwave_pivot |>
  filter(year == latest_year) |>
  left_join(india_states) |>
  add_row(
    state = "Jammu and Kashmir",
    heatwave_days = NA,
    geometry = india_states |>
      filter(str_detect(state, "Jammu")) |>
      pull(geometry)
  ) |>
  st_as_sf()

average_days <- heatwave_pivot |>
  summarise(avg_heatwave_days = mean(heatwave_days, na.rm = TRUE)) |>
  pull(avg_heatwave_days)

top_states <- heatwave_pivot |>
  group_by(state) |>
  summarise(avg_hw = mean(heatwave_days, na.rm = TRUE)) |>
  top_n(6, avg_hw) |>
  pull(state)

title_text <- "<span style='color:#51628e;'>**Who Feels the Heat? A Regional View of India's Heatwaves**</span>"
subtitle_text <- "MoSPI data reveals diverging trajectories of extreme heat exposure across Indian states from 2010 to 2024"
caption_text <- str_glue(
  "**Design: Nithin**<br>",
  "**Data: MoSPI**"
)
footnote_text <- glue::glue(
  "Note: The following states were removed due to incomplete data — {format_list(removed_states)}."
)


facet_plot <- heatwave_pivot_no_na |>
  ggplot() +
  geom_line(
    aes(x = year, y = heatwave_days, group = state),
    color = "#ED344A",
    linewidth = 1.2
  ) +
  geom_point(
    data = heatwave_pivot_no_na |>
      filter(year == max(year)),
    mapping = aes(x = year, y = heatwave_days),
    size = 4,
    shape = 21,
    fill = "#ED344A",
    color = "#E9D8CB"
  ) +

  # Highlight dims others but doesn't override manual color
  gghighlight(
    use_direct_label = FALSE,
    unhighlighted_params = list(alpha = 0.35)
  ) +
  geom_hline(
    yintercept = average_days,
    color = "#383635",
    linewidth = 0.75
  ) +
  geom_text(
    data = heatwave_pivot_no_na %>%
      group_by(state) %>%
      slice_max(year),
    aes(
      x = year,
      y = heatwave_days,
      color = state,
      label = round(heatwave_days)
    ),
    hjust = -.35,
    vjust = 1.45,
    size = 3.5,
    family = font,
    fontface = "bold"
  ) +
  scale_x_date(
    position = "top",
    breaks = seq(as.Date("2014-01-01"), as.Date("2024-01-01"), by = "5 years"),
    date_labels = "%Y",
    expand = expansion(add = c(0, NA))
  ) +
  scale_y_continuous(
    breaks = seq(0, 300, 10)
  ) +
  coord_cartesian(clip = "off") +
  facet_wrap(~state, scales = "free_x", nrow = 4) +
  theme_minimal() +
  theme(
    text = element_text(family = "open-sans"),
    plot.title = element_markdown(
      size = 30,
      face = "bold",
      family = "neuton",
      margin = margin(t = 1, b = 1.5, unit = "lines")
    ),
    plot.subtitle = element_text(
      size = 13,
      family = "newsreader",
      margin = margin(b = 1, unit = "lines")
    ),
    plot.title.position = "plot",
    plot.caption = element_markdown(
      size = 10,
      lineheight = 1.2,
      hjust = 0,
      margin = margin(t = 1.5, unit = "lines")
    ),
    plot.caption.position = "plot",
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_line(color = "#CABEB0"),
    panel.grid.minor.y = element_blank(),
    panel.spacing.x = unit(2, "lines"),
    strip.placement = "outside",
    strip.text = element_text(
      size = 12,
      face = "bold",
      hjust = 0,
      margin = margin(t = 5, r = 5, b = 13, l = 5) # top, right, bottom, left
    ),
    axis.text = element_text(size = 12),
    axis.ticks.x = element_line(color = "#958B82"),
    plot.background = element_rect(
      fill = "#FFF1E5",
      color = "transparent"
    ),
    plot.margin = margin(t = 30, r = 35, b = 30, l = 35),
    legend.position = "none"
  ) +
  labs(
    x = NULL,
    y = NULL,
    color = NULL
  )


map_plot <- ggplot(map_data) +
  geom_sf(aes(fill = heatwave_days), color = "white") +
  scale_fill_viridis_c(name = "Heatwave Days", option = "magma") +
  theme_minimal() +
  theme(
    text = element_text(family = "open-sans"),
    plot.title = element_markdown(
      size = 30,
      face = "bold",
      family = "neuton",
      margin = margin(t = 1, b = 1.5, unit = "lines")
    ),
    plot.subtitle = element_text(
      size = 13,
      family = "newsreader",
      margin = margin(b = 1, unit = "lines")
    ),
    plot.title.position = "plot",
    plot.caption = element_markdown(
      size = 10,
      lineheight = 1.2,
      hjust = 0,
      margin = margin(t = 1.5, unit = "lines")
    ),
    plot.caption.position = "plot",
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_line(color = "#CABEB0"),
    panel.grid.minor.y = element_blank(),
    panel.spacing.x = unit(2, "lines"),
    strip.placement = "outside",
    strip.text = element_text(
      size = 12,
      face = "bold",
      hjust = 0,
      margin = margin(t = 5, r = 5, b = 13, l = 5) # top, right, bottom, left
    ),
    axis.text = element_text(size = 12),
    axis.ticks.x = element_line(color = "#958B82"),
    plot.background = element_rect(
      fill = "#FFF1E5",
      color = "transparent"
    ),
    plot.margin = margin(t = 30, r = 35, b = 30, l = 35)
  )

ggplotly(map_plot)

full_plt <- facet_plot +
  map_plot +
  plot_layout(ncol = 2, widths = c(2, 1)) +
  plot_annotation(
    title = title_text,
    subtitle = subtitle_text,
    caption = caption_text,
    theme = theme(
      plot.title = element_markdown(
        size = 30,
        face = "bold",
        family = "neuton"
      ),
      plot.subtitle = element_text(size = 13, family = "newsreader"),
      plot.caption = element_markdown(size = 10, lineheight = 1.2, hjust = 0),
      plot.background = element_rect(
        fill = "#FFF1E5",
        color = "transparent"
      )
    )
  )

ggsave(
  "heat.png",
  plot = full_plt,
  width = 16,
  height = 10,
  dpi = 100, # Higher DPI = better resolution
  type = "cairo", # Use Cairo graphics
  device = "png"
)


# Record ----
gg_record(
  dir = file.path(here("recording")),
  device = "png", # we need to set the Cairo device
  width = 16,
  height = 10
)

gg_playback(
  name = file.path(here("recording", "heat.gif")),
  first_image_duration = 4,
  last_image_duration = 12,
  frame_duration = .5,
  image_resize = 900,
  width = 800,
  height = 800
)


# Function to generate map per state
walk(unique(india_states$state), function(st) {
  state_plot <- ggplot() +
    #geom_sf(data = india_states, fill = "#f0f0f0", color = "white") +
    geom_sf(data = subset(india_states, state == st), fill = "#e63946") +
    coord_sf() +
    theme_void()

  ggsave(
    filename = paste0("maps/", st, ".png"),
    plot = state_plot,
    width = 3,
    height = 3,
    dpi = 100
  )
})
