library(sf)
library(tidyverse)

data_path <- "/Users/uniebo/Desktop/ENSAE/cours/methods in quantitative sociology/team work/spatial data"
iris_idf <- st_read(file.path(data_path, "iris.geojson"))
green_poly <- st_read(file.path(data_path, "espaces_verts.geojson"))
green_csv <- read_csv2(file.path(data_path, "espaces_verts.csv"))

names(iris_idf)
names(green_poly)
names(green_csv)

table(green_poly$type_ev, useNA = "ifany")
table(green_poly$categorie, useNA = "ifany")

# 1. Prepare IRIS boundaries
iris_paris <- iris_idf %>%
  filter(dep == "75") %>%
  st_transform(2154) %>%
  st_make_valid() %>%
  mutate(area_iris = as.numeric(st_area(geometry)))

# 2. Choropleth map
# 2.1 Select public green spaces
public_types <- c(
  "Bois",
  "Promenades ouvertes",
  "Jardinets décoratifs",
  "Végétalisation d'espace public"
)

green_public <- green_poly %>%
  filter(type_ev %in% public_types) %>%
  st_transform(2154) %>%
  st_make_valid()

# 2.2 Calculate green space area by IRIS
# Merge green space geometries to avoid double counting
green_union <- st_union(st_geometry(green_public))
# Intersect green spaces with IRIS boundaries
green_intersection <- st_intersection(
  iris_paris,
  green_union
)

# Aggregate green space area by IRIS
green_area <- green_intersection %>%
  mutate(area_green = as.numeric(st_area(geometry))) %>%
  st_drop_geometry() %>%
  group_by(code_iris) %>%
  summarise(
    area_green = sum(area_green),
    .groups = "drop"
  )

# 2.3 Calculate the percentage of public green space coverage
iris_green <- iris_paris %>%
  left_join(green_area, by = "code_iris") %>%
  mutate(
    area_green = replace_na(area_green, 0),
    pct_green = area_green / area_iris * 100
  )

# Check the distribution of green space coverage
summary(iris_green$pct_green)



# 2.4 Classification of green space coverage
# Classify IRIS units according to public green space coverage
iris_green <- iris_green %>%
  mutate(
    green_class = cut(
      pct_green,
      breaks = c(-Inf, 0, 1, 5, 10, 25, Inf),
      labels = c(
        "0%",
        ">0–1%",
        ">1–5%",
        ">5–10%",
        ">10–25%",
        ">25–100%"
      )
    )
  )

# Check the distribution across classes
table(iris_green$green_class)

# 2.5 Create the choropleth map
# Map the percentage of public green space coverage by IRIS
map_choropleth <- ggplot(iris_green) +
  geom_sf(
    aes(fill = green_class),
    color = "grey75",
    linewidth = 0.1
  ) +
  scale_fill_manual(
    values = c(
      "#F2F2F2",
      "#EDF8E9",
      "#BAE4B3",
      "#74C476",
      "#31A354",
      "#006D2C"
    ),
    name = "Public green\nspace coverage",
    drop = FALSE
  ) +
  labs(
    title = "Public Green Space Coverage in Paris",
    caption = "Source: Paris Open Data – Espaces verts et assimilés"
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold")
  )

map_choropleth


# 3. Point map
# 3.1 Select public parks, gardens and squares
green_points_data <- green_csv %>%
  filter(
    `Catégorie` %in% c("Parc", "Jardin", "Square"),
    `Typologie d'espace vert` %in% public_types,
    !is.na(`Geo point`)
  ) %>%
  distinct(`Identifiant espace vert`, .keep_all = TRUE)

# Check the facility types and geographical coordinates
table(green_points_data$`Catégorie`)
head(green_points_data$`Geo point`)


# 3.2 Convert geographical coordinates into spatial points
# Separate latitude and longitude
green_points <- green_points_data %>%
  separate(
    `Geo point`,
    into = c("latitude", "longitude"),
    sep = ",",
    convert = TRUE
  ) %>%
  
  # Remove missing coordinates
  drop_na(latitude, longitude) %>%
  
  # Convert coordinates into spatial points
  st_as_sf(
    coords = c("longitude", "latitude"),
    crs = 4326
  ) %>%
  
  # Transform the CRS to Lambert-93
  st_transform(2154)

# Retain points located within Paris
green_points <- st_filter(
  green_points,
  st_union(st_geometry(iris_paris))
)

# Check the number of facilities by category
table(green_points$`Catégorie`)


# 3.3 Create the point map
# Create the combined choropleth and point map

figure5 <- ggplot() +
  
  # Layer 1: Share of IRIS area occupied by public green spaces
  geom_sf(
    data = iris_green,
    aes(fill = green_class),
    color = "grey80",
    linewidth = 0.08
  ) +
  
  # Layer 2: Locations of parks, gardens and squares
  geom_sf(
    data = green_points,
    aes(
      color = `Catégorie`,
      shape = `Catégorie`
    ),
    size = 1.1,
    alpha = 0.95
  ) +
  
  # Sequential colour scale for public green space coverage
  scale_fill_manual(
    values = c(
      "#F5F5F5",
      "#EDF5E9",
      "#CDE5C4",
      "#A3CCA0",
      "#70AB76",
      "#387C49"
    ),
    name = "Public green space area (% of IRIS)",
    drop = FALSE
  ) +
  
  # Assign different colours to facility types
  scale_color_manual(
    values = c(
      "Parc" = "#D18B47",
      "Jardin" = "#467BA7",
      "Square" = "#9475AE"
    ),
    breaks = c("Parc", "Jardin", "Square"),
    name = "Green space type"
  ) +
  
  # Assign different shapes to facility types
  scale_shape_manual(
    values = c(
      "Parc" = 17,     # Triangle
      "Jardin" = 16,   # Circle
      "Square" = 15    # Square
    ),
    breaks = c("Parc", "Jardin", "Square"),
    name = "Green space type"
  ) +
  
  # Arrange and customize the legends
  guides(
    fill = guide_legend(
      order = 1,
      title.position = "top",
      nrow = 1
    ),
    color = guide_legend(
      order = 2,
      title.position = "top",
      nrow = 1,
      override.aes = list(
        shape = c(17, 16, 15),
        size = 2.8,
        alpha = 1
      )
    ),
    shape = "none"
  ) +
  
  # Add title, subtitle and data source
  labs(
    title = "Public Green Spaces in Paris",
    subtitle = paste0(
      "Share of IRIS area occupied by public green spaces\n",
      "and location of parks, gardens and squares"
    ),
    caption = "Source: Paris Open Data – Espaces verts et assimilés"
  ) +
  
  # Customize map layout
  theme_void(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 8),
    plot.title = element_text(
      size = 16,
      face = "bold"
    ),
    plot.subtitle = element_text(
      size = 10,
      color = "grey40"
    ),
    plot.caption = element_text(
      size = 8,
      color = "grey50",
      hjust = 0
    ),
    plot.title.position = "plot",
    plot.margin = margin(15, 15, 15, 15)
  )

# Display the final map
figure5
