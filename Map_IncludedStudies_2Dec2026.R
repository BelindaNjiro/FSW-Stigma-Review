# 1. Install required packages if you don't have them already
packages <- c("ggplot2", "dplyr", "sf", "rnaturalearth", "rnaturalearthdata")
installed_packages <- packages %in% rownames(installed.packages())
if(any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

# 2. Load the libraries
library(ggplot2)
library(dplyr)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

# 3. Create the data frame from your frequencies
review_data <- data.frame(
  Country = c("Argentina", "Brazil", "Burkina Faso", "Cabo Verde", "Cambodia",
              "Cameroon", "Canada", "China", "Côte d'Ivoire", "Dominican Republic",
              "Eswatini", "Gambia", "Ghana", "Guinea-Bissau", "India",
              "Iran", "Kenya", "Lesotho", "Mozambique", "Nepal",
              "Nigeria", "Papua New Guinea", "Russia", "Senegal", "South Africa",
              "South Sudan", "Sudan", "Tanzania", "Thailand", "Togo",
              "Uganda", "Zimbabwe"),
  Count = c(1, 1, 2, 1, 1,
            2, 1, 2, 1, 5,
            1, 2, 1, 1, 1,
            2, 1, 1, 1, 1,
            1, 1, 2, 2, 3,
            1, 1, 3, 1, 2,
            4, 1)
)

# 4. Load the world map
world <- ne_countries(scale = "medium", returnclass = "sf")

# 5. Resolve name variations so the data matches the 'rnaturalearth' naming conventions perfectly
review_data$Country[review_data$Country == "Côte d'Ivoire"] <- "Ivory Coast"
review_data$Country[review_data$Country == "Eswatini"] <- "eSwatini"
review_data$Country[review_data$Country == "Tanzania"] <- "United Republic of Tanzania"

# 6. Join the map data with your review frequencies
# (Using left_join so the whole map stays, but only included countries get color values)
world_map_data <- world %>%
  left_join(review_data, by = c("name" = "Country"))

# 7. Generate the plot
map_plot <- ggplot(data = world_map_data) +
  geom_sf(aes(fill = Count), color = "gray30", size = 0.2) +
  scale_fill_gradient(
    low = "#fee5d9",     # Light red tint
    high = "#cb181d",    # Deep red
    na.value = "gray90", # Light gray for countries with 0 appearances
    name = "Number of studies",
    breaks = seq(1, 5, by = 1)
  ) +
  theme_void() +   # Removes background grids/axes (best for clean maps)
  labs(
    title = "Geographic Distribution of Included Studies",
    subtitle = "Number of times a country appears in the included studies"
  ) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12, margin = margin(b=10)),
    legend.key.width = unit(1.5, "cm")
  )

# 8. View the plot in RStudio
print(map_plot)

# 9. Save as a high-resolution PNG (300 dpi is ideal for PhD/journal submission)
ggsave("SR_Study_Map.png", plot = map_plot, width = 10, height = 6, dpi = 300)