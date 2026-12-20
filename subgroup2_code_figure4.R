# Libraries
library(sf)
library(dplyr)
library(ggplot2)
library(readr)
library(scales)

# Import datasets
iris_idf <- st_read("iris.geojson", quiet = TRUE)

green_poly <- st_read("espaces_verts.geojson", quiet = TRUE)

revenus <- read_delim(
  "BASE_TD_FILO_IRIS_2021_DEC.csv",
  delim = ";",
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
)

# Check datasets
names(iris_idf)
names(green_poly)
names(revenus)

nrow(iris_idf)
nrow(green_poly)
nrow(revenus)

# Select Paris IRIS and use Lambert-93
iris_paris <- iris_idf %>%
  filter(startsWith(as.character(code_insee), "75")) %>%
  mutate(code_iris = as.character(code_iris)) %>%
  st_transform(2154) %>%
  st_make_valid()

revenus_paris <- revenus %>%
  transmute(
    code_iris = trimws(IRIS),
    DEC_MED21 = suppressWarnings(
      as.numeric(gsub(",", ".", DEC_MED21, fixed = TRUE))
    )
  ) %>%
  filter(code_iris %in% iris_paris$code_iris)

stopifnot(!anyDuplicated(revenus_paris$code_iris))

iris_revenus <- iris_paris %>%
  left_join(revenus_paris, by = "code_iris")

# Vérifications
nrow(iris_revenus)
summary(iris_revenus$DEC_MED21)
sum(is.na(iris_revenus$DEC_MED21))

parcs_publics <- green_poly %>%
  filter(
    type_ev == "Promenades ouvertes",
    categorie %in% c("Parc", "Jardin", "Square")
  ) %>%
  st_transform(2154) %>%
  st_make_valid() %>%
  filter(!st_is_empty(geometry))

parcs_publics <- st_filter(
  parcs_publics,
  st_union(st_geometry(iris_paris))
)

# Vérifications
table(parcs_publics$categorie)
nrow(parcs_publics)

iris_points <- suppressWarnings(
  st_point_on_surface(iris_revenus)
)

nearest_park <- st_nearest_feature(
  iris_points,
  parcs_publics
)

iris_points$distance_m <- as.numeric(
  st_distance(
    iris_points,
    parcs_publics[nearest_park, ],
    by_element = TRUE
  )
)

iris_revenus$distance_m <- iris_points$distance_m

summary(iris_points$distance_m)

# ==========================================
# Figure 4 - Choropleth and proportional symbols
# ==========================================

income_breaks <- unique(as.numeric(
  quantile(iris_revenus$DEC_MED21, na.rm = TRUE)
))

points_plot <- iris_points %>%
  filter(!is.na(DEC_MED21)) %>%
  arrange(desc(distance_m))

figure4 <- ggplot() +
  
  # Layer 1: Median income by IRIS
  geom_sf(
    data = iris_revenus,
    aes(fill = DEC_MED21),
    color = "white",
    linewidth = 0.15
  ) +
  
  # Layer 2: Proportional circles
  geom_sf(
    data = filter(points_plot, distance_m > 0),
    aes(size = distance_m),
    shape = 21,
    color = "#252525",
    fill = NA,
    stroke = 0.35,
    alpha = 0.9
  ) +
  
  # Zero distances
  geom_sf(
    data = filter(points_plot, distance_m == 0),
    shape = 16,
    size = 0.5,
    color = "#252525"
  ) +
  
  # Income colour scale
  scale_fill_distiller(
    type = "seq",
    palette = "Greens",
    direction = 1,
    breaks = income_breaks,
    labels = label_number(
      big.mark = " ",
      accuracy = 1
    ),
    na.value = "grey90",
    name = "Median declared income\n(€/CU/year)"
  ) +
  
  # Proportional circle scale
  scale_size_area(
    max_size = 5,
    limits = c(0, 1100),
    breaks = c(100, 300, 600, 1000),
    name = "Distance to nearest\npublic green space (m)"
  ) +
  
  guides(
    fill = guide_colourbar(order = 1),
    size = guide_legend(order = 2)
  ) +
  
  labs(
    title = "Income and proximity to public green spaces in Paris",
    subtitle = paste(
      "Median declared income and distance to the nearest",
      "public park, garden or square by IRIS",
      sep = "\n"
    ),
    caption = paste(
      "Sources: INSEE – Filosofi 2021; IGN–INSEE; Paris Open Data.",
      "Euclidean distance in Lambert-93. Grey: missing income.",
      "Small solid dots: zero distance.",
      sep = "\n"
    )
  ) +
  
  theme_void(base_size = 11) +
  
  theme(
    legend.position = "right",
    legend.box = "vertical",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9),
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 11, color = "grey40"),
    plot.caption = element_text(
      size = 8,
      color = "grey50",
      hjust = 0
    ),
    plot.title.position = "plot",
    plot.margin = margin(15, 15, 15, 15)
  )

figure4

resultats_quartiles <- iris_revenus %>%
  st_drop_geometry() %>%
  filter(!is.na(DEC_MED21)) %>%
  mutate(
    quartile_revenu = ntile(DEC_MED21, 4)
  ) %>%
  group_by(quartile_revenu) %>%
  summarise(
    n_IRIS = n(),
    revenu_median = median(DEC_MED21),
    distance_moyenne = mean(distance_m),
    distance_mediane = median(distance_m),
    part_a_300m = mean(distance_m <= 300) * 100,
    .groups = "drop"
  )

print(resultats_quartiles, width = Inf)

cor(
  iris_revenus$DEC_MED21,
  iris_revenus$distance_m,
  method = "spearman",
  use = "complete.obs"
)

figure4_final <- figure4 +
  
  scale_fill_distiller(
    type = "seq",
    palette = "Greens",
    direction = 1,
    breaks = c(15000, 30000, 45000, 60000, 75000),
    labels = label_number(big.mark = " ", accuracy = 1),
    na.value = "grey90",
    name = "Median declared income (€/CU/year)"
  ) +
  
  scale_size_area(
    max_size = 3.8,
    limits = c(0, 1100),
    breaks = c(100, 300, 600, 1000),
    name = "Distance to nearest public green space (m)"
  ) +
  
  guides(
    fill = guide_colourbar(
      order = 1,
      direction = "horizontal",
      title.position = "top",
      barwidth = grid::unit(8, "cm"),
      barheight = grid::unit(0.35, "cm")
    ),
    size = guide_legend(
      order = 2,
      direction = "horizontal",
      title.position = "top",
      nrow = 1
    )
  ) +
  
  labs(
    title = "Income and proximity to public green spaces in Paris",
    subtitle = paste(
      "Median declared income and distance to the nearest",
      "public park, garden or square by IRIS",
      sep = "\n"
    ),
    caption = paste(
      "Sources: INSEE – Filosofi 2021; IGN–INSEE; Paris Open Data (December 2026).",
      "Grey: missing income. Small solid dots: zero distance.",
      "Distances measured from a representative point within each IRIS.",
      sep = "\n"
    )
  ) +
  
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    plot.title = element_text(size = 15, face = "bold")
  )

figure4_final

ggsave(
  "figure4.png",
  plot = figure4_final,
  width = 10,
  height = 8,
  dpi = 300,
  bg = "white"
)

ggsave(
  "figure4.pdf",
  plot = figure4_final,
  width = 10,
  height = 8
)

##Figure 4 reveals a positive association between median declared income 
##and distance to the nearest public green space. Among the 864 IRIS units with 
##available income data, the median distance increases from 114 metres in the 
##lowest income quartile to 191 metres in the highest income quartile. 
##Furthermore, 93.5% of IRIS units in the lowest income quartile are located 
##within 300 metres of a public green space, compared with 76.9% in the highest 
##quartile. The positive Spearman correlation (ρ = 0.247) further supports 
##this descriptive pattern. Taken together, these findings suggest that proximity 
##to public green spaces may partially compensate for socioeconomic inequalities 
##in private vegetation cover. However, geographical proximity does not necessarily
##translate into equal access, as this indicator does not account for walking routes
##, green-space quality, surface area or actual usage.