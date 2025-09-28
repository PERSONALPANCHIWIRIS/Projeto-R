library(ggplot2)
library(readxl)

wine_data <- read_excel("wine_prod_EU.xlsx")

str(wine_data)
head(wine_data)

wine_post_category <- wine_data[!is.na(wine_data$Category) & wine_data$Category != "-", ]


wine_clean <- wine_post_category[wine_post_category$`Product Group` != "Non-Vinified", ]

wine_clean <- wine_clean[wine_clean$Year == 2012, ]

target_countries <- c("France", "Italy", "Spain", "Portugal", "Germany")

wine_clean$Country_Group <- ifelse(wine_clean$`Member State` %in% target_countries, 
                                   wine_clean$`Member State`, 
                                   "Others")

wine_summary <- aggregate(Availability ~ Country_Group + Category, 
                          data = wine_clean, 
                          FUN = sum, 
                          na.rm = TRUE)

names(wine_summary)[names(wine_summary) == "Availability"] <- "Total_Availability"

wine_summary$Country_Group <- factor(wine_summary$Country_Group, 
                                     levels = c("France", "Italy", "Spain", 
                                                "Portugal", "Germany", "Others"))


p <- ggplot(wine_summary, aes(x = Country_Group, y = Total_Availability, fill = Category)) +
  geom_bar(stat = "identity", position = "dodge", alpha = 0.8) +
  scale_fill_brewer(type = "qual", palette = "Set1", name = "Wine Category") +
  labs(
    title = "Wine Availability by Category and Country in 2012",
    subtitle = "Availability in 10³ hL",
    x = "Country",
    y = "Total Availability (10³ hL)",
    caption = "Data source: European Commission\nOthers = All EU countries except France, Italy, Spain, Portugal, Germany"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 12, hjust = 0.5),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.text.y = element_text(size = 10),
    legend.title = element_text(size = 11, face = "bold"),
    legend.text = element_text(size = 10),
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(size = 9, hjust = 0)
  ) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE))

p <- p + scale_y_continuous(labels = function(x) format(x, big.mark = ",", scientific = FALSE))

print(p)

ggsave("eu_wine_availability_countries_2012.png", plot = p, 
       width = 12, height = 8, dpi = 300)

