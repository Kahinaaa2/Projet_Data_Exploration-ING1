
# 1. Histogramme Rendement 
hist(df$rendement, 
     main = "Distribution des Rendements",
     xlab = "Rendement (%)",
     ylab = "Fréquence",
     col = "seagreen3", 
     border = "white",
     breaks = 10)

# Ajout d'une ligne pour le seuil de 0%
abline(v = 0, col = "red", lwd = 2, lty = 2)

# 2.Histogramme des commissions
hist(Dataset$commission,
     main = "Distribution des Commissions",
     xlab = "Commission",
     ylab = "Fréquence",
     col = "gold",
     border = "darkorange",
     breaks = 8)

# Ligne pour la moyenne
abline(v = mean(Dataset$commission, na.rm = TRUE),
       col = "red", lwd = 2, lty = 2)

# Ligne pour la médiane
abline(v = median(Dataset$commission, na.rm = TRUE),
       col = "green", lwd = 2, lty = 2)

# 3. Histo du montant total : df$montant_total <- df$prix_unitaire * df$quantite

hist(df$montant_total, 
     main = "Répartition de l'Exposition en Capital",
     xlab = "Montant Total (€)",
     ylab = "Fréquence",
     col = "gold", 
     border = "white",
     breaks = 15)


# 4. Création du Diagramme en Barres pour Devise
barplot(
  Effectif_Devise,
  col = c("blue", "green"), # Couleurs représentatives de l'EUR/USD
  main = "Répartition des Transactions par Devise",
  xlab = "", 
  ylab = "Effectif (Nombre de Transactions)",
  las = 1,           # Orientation horizontale (les noms sont très courts)
  cex.names = 1.2,   # Taille des noms des devises
  cex.axis = 1.1,    # Taille des nombres de l'Axe Y
  cex.main = 1.5     # Taille du titre principal
)

# 5. Création du Diagramme en Barres 
barplot(
  Effectif_Instrument,
  col = rainbow(length(Effectif_Instrument)), 
  main = "Répartition des Transactions par Type d'Instrument",
  xlab = "", # Laisser vide pour le titre de l'axe principal
  ylab = "Effectif (Nombre de Transactions)",
  las = 1,           # Orientation horizontale (les noms sont courts)
  cex.names = 1.2,   # Taille des noms des instruments
  cex.axis = 1.1,    # Taille des nombres de l'Axe Y
  cex.main = 1.5     # Taille du titre principal
)

# 6. Création du Diagramme en Barres avec taille de police ajustée
barplot(
  Effectif_Secteur,
  col = terrain.colors(length(Effectif_Secteur)),
  main = "Répartition des Transactions par Secteur d'Activité",
  xlab = "", # Laisser vide pour mettre le titre de l'axe plus bas
  ylab = "Effectif (Nombre de Transactions)",
  las = 2,           # Rotation des étiquettes X à 90 degrés
  cex.names = 1.2,   # **AGRANDIT LES NOMS DES SECTEURS (Axe X)**
  cex.axis = 1.1,    # Agrandit les nombres de l'Axe Y
  cex.main = 1.5     # Agrandit le titre principal du graphique
)