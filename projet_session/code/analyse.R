# Analyse des investissements sportifs saoudiens
# Auteur : Matis St-Pierre

# Chargement des packages
library(ggplot2)
library(dplyr)
library(tidyr)

# Importation des données
donnees <- read.csv("projet_session/data/investissements.csv")

# Vérification des données
print(donnees)

# Graphique 1 : Montants financiers documentés

graphique1 <- ggplot(donnees, aes(x = initiative, y = Y)) +
  geom_col(fill = "#315C4C", width = 0.6) +
  geom_text(aes(label = Y), vjust = -0.5, size = 4) +
  labs(
    title = "Les investissements sportifs saoudiens",
    subtitle = "Comparaison des trois initiatives étudiées",
    x = NULL,
    y = "Montant documenté (M$ USD)",
    caption = "Sources : AFP (2021) et Reuters (2022, 2023)."
  ) +
  scale_y_continuous(
    limits = c(0, 1100),
    expand = c(0, 0)
  ) +
 theme_minimal(base_size = 13, base_family = "Source Sans Pro")

print(graphique1)

# Graphique 2 : Comparaison des variables indépendantes

donnees_long <- donnees %>%
  pivot_longer(
    cols = c(X1, X2),
    names_to = "variable",
    values_to = "score"
  )

graphique2 <- ggplot(donnees_long,
                     aes(x = initiative, y = score,
                         fill = variable)) +
  geom_col(
    position = position_dodge(width = 0.7),
    width = 0.6,
    na.rm = TRUE
  ) +
  geom_text(
    aes(y = ifelse(is.na(score), 0.1, score),
        label = ifelse(is.na(score), "NA", score)),
    position = position_dodge(width = 0.7),
    vjust = -0.5,
    size = 4,
    family = "Source Sans Pro"
  ) +
  scale_fill_manual(
    values = c("X1" = "#315C4C", "X2" = "#C5A46D"),
    labels = c("Influence internationale anticipée (X1)",
               "Légitimation intérieure anticipée (X2)")
  ) +
  scale_y_continuous(
    breaks = 0:3,
    limits = c(0, 3.5),
    expand = c(0, 0)
  ) +
  labs(
    title = "Comparaison des variables indépendantes",
    subtitle = "Potentiels anticipés des initiatives sportives",
    x = NULL,
    y = "Score de codage",
    fill = NULL,
    caption = "Sources : AFP (2021) et Reuters (2022, 2023)."
  ) +
  theme_minimal(base_size = 13,
                base_family = "Source Sans Pro") +
  theme(legend.position = "bottom") +
guides(fill = guide_legend(nrow = 2, byrow = TRUE))

print(graphique2)

# Exportation graphiques

ggsave(
  "projet_session/images/graphique1.png",
  plot = graphique1,
  width = 9,
  height = 5,
  dpi = 300,
  bg = "white"
)

ggsave(
  "projet_session/images/graphique2.png",
  plot = graphique2,
  width = 9,
  height = 5,
  dpi = 300,
  bg = "white"
)