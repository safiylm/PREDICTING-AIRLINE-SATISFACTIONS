train = read.csv2("../data/train.csv", header= TRUE , sep = ",")
submission = read.csv('../data/sample_submission.csv', header=TRUE, sep = ",")
test = read.csv('../data/test.csv', header=TRUE, sep = ",")



"Nettoyage des donn�es
- Traiter les valeurs manquantes
- V�rifier les valeurs aberrantes
- Supprimer les colonnes inutiles
- Identifier les variables cat�gorielles"

# Nombre de valeurs manquantes par colonne
colSums(is.na(train))
#Arrival.Delay.in.Minutes 292 valeurs manquants

# Pourcentage de valeurs manquantes
colMeans(is.na(train)) * 100
#Arrival.Delay.in.Minutes 4% de valeurs manquants

#is.na() identifie les valeurs manquantes.
#colSums() compte les valeurs manquantes dans chaque colonne.
#colMeans() calcule leur proportion.

"Pourquoi est-ce important ?
 Un mod�le Machine Learning ne sait g�n�ralement pas traiter directement les valeurs manquantes. Il faut donc d�cider comment les remplacer ou les supprimer."
#

# Nombre de lignes dupliqu�es
sum(duplicated(train))

# Afficher les lignes dupliqu�es
train[duplicated(train), ]

#on supprime les doublons 
train <- train[!duplicated(train), ]

#verifie le type des variables 
str(train)

"Pour examiner les valeurs aberrantes de l'�ge :"
boxplot(
  train$Age,
  main = "Distribution des �ges",
  ylab = "�ge",
  col = "lightblue"
)
boxplot(
  train$Departure.Delay.in.Minutes,
  main = "Distribution des retards au d�part",
  col = "orange"
)

Q1 <- quantile(train$Age, 0.25, na.rm = TRUE)
Q3 <- quantile(train$Age, 0.75, na.rm = TRUE)

IQR_age <- IQR(train$Age, na.rm = TRUE)

borne_inf <- Q1 - 1.5 * IQR_age
borne_sup <- Q3 + 1.5 * IQR_age

train[train$Age < borne_inf | train$Age > borne_sup, ]
"� retenir : une valeur aberrante n'est pas forc�ment une erreur. Ne la supprime pas automatiquement.
Un retard important peut �tre une v�ritable information utile pour pr�dire la satisfaction."


