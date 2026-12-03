# Ecologia numérica BA 2026–2027
# Gráficos exploratórios

library(ggplot2)

dados <- read.csv("dados.csv", na.strings = "NA", stringsAsFactors = FALSE)
dados_ok <- subset(dados, !is.na(Diametro) & !is.na(Area_musgo))

# 1) Diâmetro vs área de musgo, por local
p1 <- ggplot(dados_ok, aes(x = Diametro, y = Area_musgo, colour = Local)) +
  geom_point(size = 2.5, alpha = 0.8) +
  scale_y_continuous(trans = "log10") +
  labs(
    title = "Área de musgo em função do diâmetro",
    x = "Diâmetro (cm)",
    y = "Área de musgo (escala log10)",
    colour = "Local"
  ) +
  theme_minimal(base_size = 12)

# 2) Área de musgo por exposição solar
p2 <- ggplot(dados_ok, aes(x = Sol, y = Area_musgo, fill = Sol)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.6) +
  scale_y_continuous(trans = "log10") +
  facet_wrap(~ Local) +
  labs(
    title = "Área de musgo segundo a exposição solar",
    x = "Sol",
    y = "Área de musgo (escala log10)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")

print(p1)
print(p2)

ggsave("grafico1_diametro_vs_musgo.png", p1, width = 8, height = 5, dpi = 150)
ggsave("grafico2_musgo_por_sol.png", p2, width = 8, height = 5, dpi = 150)
