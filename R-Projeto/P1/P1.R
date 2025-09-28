library(ggplot2)

wine_data <- read.csv("winequality-white-q5.csv", header = TRUE)


density_col <- 8  # densidade
quality_col <- 12 # qualidade

plot_data <- data.frame(
  density = wine_data[, density_col],
  quality = as.factor(wine_data[, quality_col]),
  sqrt_density = sqrt(wine_data[, density_col])
)

#Identificar outliers
identify_outliers <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1 #meio
  lower_bound <- Q1 - 1.5 * IQR
  upper_bound <- Q3 + 1.5 * IQR
  return(x < lower_bound | x > upper_bound)
}

#Mete os outliers na data
plot_data$is_outlier <- as.logical(ave(plot_data$sqrt_density, plot_data$quality, FUN = identify_outliers))

p <- ggplot(plot_data, aes(x = quality, y = sqrt_density)) +
  geom_boxplot(
    aes(fill = quality),
    alpha = 0.7,
    outlier.shape = NA,  
    width = 0.6          
  ) +
  geom_jitter(
    data = plot_data[plot_data$is_outlier == FALSE, ],
    aes(color = quality),
    width = 0.15, 
    alpha = 0.0, #apagar os pontos todos
    size = 0.8
  ) +
  geom_jitter(
    data = plot_data[plot_data$is_outlier == TRUE, ],
    width = 0.35,
    height = 0.0, 
    alpha = 0.5, #Meio transparente
    size = 2.5,
    color = "red"
  ) +
  scale_fill_brewer(type = "seq", palette = "Blues", name = "Wine Quality") +
  scale_color_brewer(type = "seq", palette = "Blues", name = "Wine Quality") +
  labs(
    title = "Relationship between Square Root of Wine Density and Quality",
    subtitle = "White Wine Quality Assessment (n = 4,898 samples)",
    x = "Wine Quality (1 = Poor, 5 = Excellent)",
    y = "Square Root of Density",
    caption = "Red dots highlight outliers with reduced overlap."
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

#Display
print(p)


ggsave("wine_quality_density_boxplot.png", plot = p, 
        width = 10, height = 6, dpi = 300)


