library(ggplot2)
clima <- read.csv("clima.csv", stringsAsFactors = FALSE)

clima$Data <- as.POSIXct(clima$Data, format = "%Y-%m-%d %H:%M:%S")

clima_julho_2012 <- subset(clima, format(Data, "%Y-%m") == "2012-07")

clima_julho_2012$Dia <- as.Date(clima_julho_2012$Data)

mediana_diaria <- aggregate(Poluição ~ Dia, data = clima_julho_2012, median)
names(mediana_diaria)[2] <- "Mediana"

clima_julho_2012 <- merge(clima_julho_2012, mediana_diaria, by.x = "Dia", by.y = "Dia")

p <- ggplot(clima_julho_2012, aes(x = Data)) +
  geom_line(aes(y = Poluição, color = "Poluição horária"), alpha = 0.5) +
  geom_line(aes(y = Mediana, color = "Mediana diária"), size = 1) +
  scale_color_manual(values = c("Poluição horária" = "blue", 
                                "Mediana diária" = "darkred")) +
  labs(
    title = "Variação horária da Poluição em julho de 2012",
    subtitle = "Inclui linha da mediana diária a vermelho. Poluição horária a azul",
    x = "Data e hora",
    y = "Índice de Poluição",
    caption = "Fonte: Kaggle"
  ) +
  theme_minimal() + 
  theme(
    legend.position = "None",
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
  )

print(p)

ggsave("poluição_horaria_07_2012.png", plot = p, 
       width = 12, height = 8, dpi = 300)
