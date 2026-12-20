library(sf)
library(ggplot2)
library(dplyr)


# Importer les contours des IRIS
iris <- st_read("~/Desktop/quant_socio/projet/iris.geojson")

# Garder uniquement les IRIS de Paris (département 75)
iris_paris <- iris %>%
  filter(startsWith(as.character(code_insee), "75"))


# Importer les données INSEE
revenus <- read.csv("~/Desktop/quant_socio/projet/base_IRIS_revenus_2021/BASE_TD_FILO_IRIS_2021_DEC.csv", sep = ";")

iris_revenus <- merge(x = iris_paris, y = revenus, by.x = "code_iris", by.y = "IRIS", all.x = TRUE)

iris_revenus$DEC_MED21 <- as.numeric(iris_revenus$DEC_MED21)

hist(iris_revenus$DEC_MED21, main = "Histogramme des revenus médians à Paris (2021)", xlab = "Revenus médians", border = "#176B3A", col = "#A8D5A2")

#création de classes de revenus 
# Create five income classes
iris_revenus$revenu_class <- cut(
  iris_revenus$DEC_MED21,
  breaks = quantile(iris_revenus$DEC_MED21,probs = seq(0, 1, 0.2), na.rm = TRUE),
  include.lowest = TRUE,
  labels = c("Lowest incomes","Low incomes","Middle incomes","High incomes","Highest incomes"))

table(iris_revenus$revenu_class, useNA = "ifany")


# FIGURE -------------------------------

# Create the choropleth map

map_revenus <- ggplot(iris_revenus) +
  
  geom_sf(
    aes(fill = revenu_class),
    color = "grey80",
    linewidth = 0.12) +
  
  scale_fill_manual(
    values = c("Lowest incomes" = "#F2F2F2","Low incomes" = "#D9EAD3","Middle incomes" = "#A8D5A2","High incomes" = "#5BAE70","Highest incomes" = "#176B3A"),
    name = "Median income",drop = FALSE,na.value = "grey85") +
  
  labs(title = "Income distribution across Paris",
    subtitle = paste0("Median disposable income per consumption unit\n","by IRIS – 2021"),
    caption = "Source: INSEE – Filosofi 2021") +
  
  theme_void(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.title = element_text(size = 9,face = "bold"),
    legend.text = element_text(size = 8),
    
    plot.title = element_text(size = 16,face = "bold"),
    plot.subtitle = element_text(size = 10,color = "grey40"),
    plot.caption = element_text(size = 8,color = "grey50",hjust = 0),
    plot.title.position = "plot",
    plot.margin = margin(15, 15, 15, 15))


map_revenus
