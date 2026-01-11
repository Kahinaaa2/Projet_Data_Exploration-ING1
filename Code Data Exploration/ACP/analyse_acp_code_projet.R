# Création de la base de données
data <- data.frame(
  Transaction = 1:24,
  Montant = c(10550,20240,10500,6795,7880,21090,79970,2910,18450,7175,
              20800,22110,6580,8775,18920,25500,3720,19760,6180,22190,
              21210,4800,7462.5,21750),
  Commission = c(15,20,10,8,12,18,25,7,15,9,16,22,8.5,13,17,21,7.5,15.5,
                 9.5,16.5,20.5,8,12.5,17),
  Rendement = c(5.2,3.5,4.1,6,2.8,5.5,3.2,6.3,4,3.1,5.7,3.4,6.1,2.9,
                5.3,3.6,6.4,4.2,3,5.6,3.3,6.2,2.7,5.4)
)

row.names(data) <- paste("T",1:24,sep="")
# Analyse descriptive
summary(data[,2:4])
apply(data[,2:4], 2, sd)


# Matrice de corrélation
cor(data[,2:4])
acp <- prcomp(data[,2:4], scale. = TRUE)
summary(acp)
acp$sdev^2
var <- acp$rotation

plot(var[,1], var[,2],
     xlim=c(-1,1), ylim=c(-1,1),
     xlab="Axe 1", ylab="Axe 2",
     pch=19)
text(var[,1], var[,2], labels=rownames(var), pos=3)
symbols(0,0,circles=1, inches=FALSE, add=TRUE)
abline(h=0,v=0,col="gray")

ind <- acp$x

plot(ind[,1], ind[,2],
     xlab="Axe 1", ylab="Axe 2",
     pch=19)
text(ind[,1], ind[,2], labels=row.names(data), pos=3, cex=0.7)
abline(h=0,v=0,col="gray")

(acp$rotation)^2

var <- acp$rotation

plot(var[,1], var[,2],
     xlim = c(-1,1), ylim = c(-1,1),
     xlab = "Axe 1",
     ylab = "Axe 2",
     main = "Cercle des corrélations",
     pch = 19,
     col = c("red","blue","darkgreen"),
     cex = 1.3)

text(var[,1], var[,2],
     labels = rownames(var),
     col = c("red","blue","darkgreen"),
     pos = 3)

symbols(0, 0, circles = 1, inches = FALSE, add = TRUE)
abline(h = 0, v = 0, col = "gray", lty = 2)

ind <- acp$x

# Palette de couleurs
col_ind <- ifelse(data$Rendement < 4, "red",
                  ifelse(data$Rendement < 5.5, "orange", "darkgreen"))

plot(ind[,1], ind[,2],
     pch = 19,
     col = col_ind,
     xlab = "Axe 1",
     ylab = "Axe 2",
     main = "Projection des transactions")

text(ind[,1], ind[,2],
     labels = rownames(data),
     pos = 3,
     cex = 0.7)

abline(h = 0, v = 0, col = "gray", lty = 2)

legend("topright",
       legend = c("Rendement faible","Rendement moyen","Rendement élevé"),
       col = c("red","orange","darkgreen"),
       pch = 19)
contrib <- (acp$rotation)^2 * 100

barplot(contrib[,1],
        col = c("red","blue","darkgreen"),
        main = "Contribution des variables à l'axe 1",
        ylab = "Contribution (%)")

barplot(contrib[,2],
        col = c("red","blue","darkgreen"),
        main = "Contribution des variables à l'axe 2",
        ylab = "Contribution (%)")

cos2 <- ind^2 / rowSums(ind^2)

plot(cos2[,1], cos2[,2],
     pch = 19,
     col = "purple",
     xlab = "cos² Axe 1",
     ylab = "cos² Axe 2",
     main = "Qualité de représentation des individus")

text(cos2[,1], cos2[,2],
     labels = rownames(data),
     pos = 3,
     cex = 0.7)