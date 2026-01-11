dataset <- read.table("data.csv", header = TRUE, sep = ',', dec = ".", fileEncoding = "UTF-8")
is.numeric(dataset$rendement)
is.numeric(dataset$montant_total)


#qualitatif x quantitatif 

#rendement et type d'instrument  :
model1 <- lm(rendement~as.factor(type_instrument), data = dataset)
summary(model1)
ANOVA1 <- anova(model1) 
print(ANOVA1)

var.inter1 <- ANOVA1$`Sum Sq`[1] / 24
print(var.inter1)

var.intra1 <- ANOVA1$`Sum Sq`[2] / 24   

print(var.intra1)

#var(dataset$prix_unitaire)
#Variance total
var.total1 <- var.inter1+var.intra1
print(var.total1)
rapport1 <- var.inter1/var.total1
print(rapport1)



#qualitatif x qualitatif
#Nous allons étudier le lien entre les variables de la bourse avec la devise. 

#Tableau de contingences et des frequences

# Tableau de contingence

cont=table(dataset$type_ordre,dataset$secteur) #Donne le tableau de contingence
cont.tot=addmargins(cont) # Donne le total de chaque ligne et chaque colonne.
cont.tot

# Tableau des fréquences 

freq=cont/sum(cont) #Divise chaque element du tableau par l'effectif total.
freq.tot=addmargins(freq) 
print(freq.tot) # Donne total des chaque ligne et chaque colonne, c-a-dire les freq marginales
# ou on l'apelle aussi profil moyen ligne et profil moyen colonne


# Profils lignes
#Calculs de profils lignes

prof.lignes=prop.table(cont,1) #1pour que la somme se fait par ligne 
prof.lignes

# Représentation graphique 

plot(prof.lignes,col=heat.colors(3)) 

#Profils colonnes : on fait le même travail avec les colonnes 

prof.col=prop.table(cont,2) # 2 pour que fait la somme par colonne
prof.col

# Représentation graphique 
plot(prof.col,col=heat.colors(3)) 


#Independance des variables :
# On peut faire le test d'indépendance directement avec des commandes

resultat=chisq.test(cont) 
resultat

resultat$expected # Donne les effectifs théoriques




#quantitatif x quantitatif

#nuage de point 
plot(dataset$rendement,dataset$montant_total,main="rendement en fonction du montant total" , xlab='rendement',
     ylab = 'montant total', col ='purple', pch = 16)


# Correlation entre X et Y


cor(dataset$rendement, dataset$montant_total)

# Detreminer droite de regression de Y en fonction de X 
# Pour etablir un equation de regression de Y en X, on utilise lm(Y~X, data=nom du jeu de donn?s)

reg<-lm(montant_total ~ rendement,data=dataset ) 
coefficient=reg$coefficients

abline(coefficient[1],coefficient[2],col='red',lwd=2) 

# Coefficient de determination
summary(reg)


# Calculer les résidus 
ei=reg$residuals # Les residus du mod?le
ei

