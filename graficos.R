library(ggplot2)
library(dplyr)
library(scales)
library(ragg)

Sys.setlocale("LC_ALL", "pt_PT.UTF-8")

dados <- read.csv("dados.csv", na.strings = "NA", stringsAsFactors = FALSE,
                  fileEncoding = "UTF-8")

dados$Local <- trimws(dados$Local)
dados$Local <- as.factor(dados$Local)
dados$Especie <- as.factor(dados$Especie)
dados$Sol <- as.factor(dados$Sol)
dados$`Tem musgo?` <- factor(ifelse(is.na(dados$Area_musgo), "nao", "sim"))

# --- top 5 especies ---

top5 <- dados %>%
  filter(!is.na(Especie) & Especie != "NA") %>%
  count(Especie, name = "n") %>%
  slice_max(n, n = 5)

ggplot(top5, aes(x = reorder(Especie, n),
                 y = n,
                 fill = n)) +
  geom_col(width = 0.7) +
  geom_text(
    aes(label = n),
    hjust = -0.3,
    size = 4,
    fontface = "bold"
  ) +
  coord_flip() +
  scale_fill_gradient(
    low = "#A8D5CF",
    high = "#216B65"
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Top 5 das espécies de árvores mais frequentes",
    subtitle = "Número de árvores observadas na amostra",
    x = "Espécie",
    y = "Número de árvores"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16
    ),
    plot.subtitle = element_text(
      color = "grey40"
    ),
    panel.grid.minor = element_blank(),
    legend.position = "none",
    axis.title = element_text(face = "bold")
  )

ggsave("grafico_top5_especies.png", width = 8, height = 5, dpi = 150, device = agg_png)

# --- musgo por local ---

ggplot(dados, aes(x = Local, fill = `Tem musgo?`)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c("nao" = "#E76F51",
                               "sim" = "#2A9D8F")) +
  labs(
    title = "Presença de musgo nos diferentes locais",
    x = "Local",
    y = "Percentagem de árvores",
    fill = "Tem musgo?"
  ) +
  theme_minimal(base_size = 13)

ggsave("grafico_musgo_por_local.png", width = 8, height = 5, dpi = 150, device = agg_png)

# --- diametro vs area de musgo ---

dados_plot <- subset(dados, !is.na(Diametro) & !is.na(Area_musgo))

ggplot(dados_plot, aes(x = Diametro,
                       y = Area_musgo,
                       color = Local)) +
  geom_point(
    size = 1.5,
    alpha = 0.65
  ) +
  geom_smooth(
    aes(group = Local, fill = Local),
    method = "lm",
    formula = y ~ x,
    linewidth = 1.2,
    alpha = 0.12,
    fullrange = TRUE
  ) +
  scale_color_manual(
    values = c(
      "Monsanto" = "#287C78",
      "Lagoa de Albufeira" = "#5479A5",
      "Cucos" = "#A68BB8"
    )
  ) +
  scale_fill_manual(
    values = c(
      "Monsanto" = "#287C78",
      "Lagoa de Albufeira" = "#5479A5",
      "Cucos" = "#A68BB8"
    )
  ) +
  scale_y_sqrt() +
  coord_cartesian(
    xlim = c(0, 90)
  ) +
  scale_x_continuous(
    breaks = seq(0, 90, by = 10),
    expand = c(0, 0)
  ) +
  labs(
    title = "Relação entre o diâmetro das árvores e a área de musgo",
    subtitle = "Comparação entre os três locais de estudo",
    x = "Diâmetro da árvore",
    y = "Área de musgo",
    color = "Local",
    fill = "Local",
    caption = "Cada ponto representa uma árvore. As linhas representam regressões lineares independentes."
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 15,
      color = "#263238"
    ),
    plot.subtitle = element_text(
      color = "grey40",
      size = 11
    ),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.title = element_text(
      face = "bold"
    ),
    axis.title = element_text(
      face = "bold"
    ),
    plot.caption = element_text(
      size = 9,
      color = "grey40"
    )
  )

ggsave("grafico_diametro_vs_musgo.png", width = 8, height = 5, dpi = 150, device = agg_png)

# --- area de musgo por local ---

ggplot(dados_plot, aes(x = Local, y = Area_musgo,
                       fill = Local)) +
  geom_boxplot(alpha = 0.8, outlier.shape = NA) +
  geom_jitter(width = 0.15, alpha = 0.5) +
  scale_fill_viridis_d(option = "D") +
  labs(
    title = "Distribuição da área de musgo por local",
    x = "Local",
    y = "Área de musgo"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

ggsave("grafico_boxplot_musgo_local.png", width = 8, height = 5, dpi = 150, device = agg_png)
