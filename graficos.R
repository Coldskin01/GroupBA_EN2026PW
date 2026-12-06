# Ecologia numérica BA 2026–2027
# Análise exploratória: área de musgo ~ Sol, Local/Espécie, Diâmetro/Altura

library(ggplot2)
library(ragg)

# UTF-8 nos gráficos (evita ".." no lugar de acentos)
Sys.setlocale("LC_ALL", "pt_PT.UTF-8")

dados <- read.csv("dados.csv", na.strings = "NA", stringsAsFactors = FALSE,
                  fileEncoding = "UTF-8")
dados_ok <- subset(dados, !is.na(Area_musgo) & !is.na(Diametro))

# Sol binário: Sim = sol, Não = sombra (exclui Parcial)
dados_sol <- subset(dados_ok, Sol %in% c("Sim", "Não"))
dados_sol$Sol <- factor(dados_sol$Sol, levels = c("Não", "Sim"),
                        labels = c("Sombra", "Sol"))

tema <- theme_minimal(base_size = 12, base_family = "Helvetica")

# Y ~ X1 (binária: sombra/sol)
p1 <- ggplot(dados_sol, aes(x = Sol, y = Area_musgo, fill = Sol)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.6) +
  scale_y_continuous(trans = "log10") +
  labs(
    title = "Área de musgo segundo a exposição solar do tronco",
    x = "Exposição solar (X1)",
    y = expression("Área de musgo ("*cm^2*", escala log10)"),
    caption = "Y ~ X1; Parcial excluído"
  ) +
  tema +
  theme(legend.position = "none")

# Y ~ X2 (categórica: local)
p2 <- ggplot(dados_ok, aes(x = Local, y = Area_musgo, fill = Local)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.6) +
  scale_y_continuous(trans = "log10") +
  labs(
    title = "Área de musgo por local de amostragem",
    x = "Local (X2)",
    y = expression("Área de musgo ("*cm^2*", escala log10)"),
    caption = "Y ~ X2 (localização); espécie como variável categórica adicional"
  ) +
  tema +
  theme(legend.position = "none")

# Y ~ X3 (contínua: diâmetro)
p3 <- ggplot(dados_ok, aes(x = Diametro, y = Area_musgo, colour = Local)) +
  geom_point(size = 2.5, alpha = 0.8) +
  scale_y_continuous(trans = "log10") +
  labs(
    title = "Área de musgo em função do diâmetro do tronco",
    x = "Diâmetro do tronco (cm, X3)",
    y = expression("Área de musgo ("*cm^2*", escala log10)"),
    colour = "Local",
    caption = "Y ~ X3; altura do musgo no tronco é variável contínua adicional"
  ) +
  tema

# Extra: Y ~ Altura (posição no tronco)
dados_alt <- subset(dados_ok, !is.na(Altura))
p4 <- ggplot(dados_alt, aes(x = Altura, y = Area_musgo, colour = Local)) +
  geom_point(size = 2.5, alpha = 0.8) +
  scale_y_continuous(trans = "log10") +
  labs(
    title = "Área de musgo em função da altura no tronco",
    x = "Altura no tronco (cm)",
    y = expression("Área de musgo ("*cm^2*", escala log10)"),
    colour = "Local"
  ) +
  tema

ggsave("grafico1_Y_Sol.png", p1, width = 7, height = 5, dpi = 150, device = agg_png)
ggsave("grafico2_Y_Local.png", p2, width = 7, height = 5, dpi = 150, device = agg_png)
ggsave("grafico3_Y_Diametro.png", p3, width = 8, height = 5, dpi = 150, device = agg_png)
ggsave("grafico4_Y_Altura.png", p4, width = 8, height = 5, dpi = 150, device = agg_png)

message("Gráficos gravados com UTF-8: grafico1_Y_Sol.png ... grafico4_Y_Altura.png")
