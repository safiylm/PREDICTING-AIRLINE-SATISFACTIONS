train = read.csv2("../data/train.csv", header= TRUE , sep = ",")
submission = read.csv('../data/sample_submission.csv', header=TRUE, sep = ",")
test = read.csv('../data/test.csv', header=TRUE, sep = ",")



"###2. Analyse exploratoire###"



"Analyser les variables les plus importantes
  - Inflight wifi service
- Online boarding
- Seat comfort
- Inflight entertainment
- Food and drink
- Cleanliness"

#    - Répartition des passagers satisfaits
table(train$satisfaction)

# Pourcentage
prop.table(table(train$satisfaction)) * 100

barplot(
  table(train$satisfaction),
  main = "R�partition de la satisfaction",
  xlab = "Satisfaction",
  ylab = "Nombre de passagers",
  col = c("skyblue", "orange")
)


##    - Satisfaction selon l'âge
train_age = split(train, train$Age)

train$Tranche_age <- cut(
  train$Age,
  breaks = c(0, 18, 30, 45, 60, Inf),
  labels = c("Moins de 18", "18-30", "31-45", "46-60", "Plus de 60")
)
table(train$Tranche_age, train$satisfaction)

prop.table(
  table(train$Tranche_age, train$satisfaction),
  margin = 1
) * 100


#    - Satisfaction selon la classe
table(train$Class, train$satisfaction)
prop.table(
  table(train$Class, train$satisfaction), 
  margin=1
)*100


#    - Satisfaction selon le type de voyage
table(train$Type.of.Travel, train$satisfaction)
prop.table(
  table(train$Type.of.Travel, train$satisfaction),
  margin=1
)*100


#    - Influence du Wi-Fi, du confort et des retards
wifi_satisfaction <- prop.table(
  table(train$Inflight.wifi.service, train$satisfaction),
  margin = 1
) * 100

round(wifi_satisfaction, 2)

barplot(
  wifi_satisfaction[, "satisfied"],
  main = "Satisfaction selon la qualit� du Wi-Fi",
  xlab = "Note du Wi-Fi",
  ylab = "Pourcentage de satisfaits",
  col = "lightblue"
)



confort_satisfaction <- prop.table(
  table(train$Seat.comfort, train$satisfaction),
  margin = 1
) * 100

round(confort_satisfaction, 2)

#L'objectif est de d�terminer quels services sont associ�s aux taux de satisfaction les plus �lev�s.



aggregate(
  Departure.Delay.in.Minutes ~ satisfaction,
  data = train,
  FUN = mean,
  na.rm = TRUE
)

aggregate(
  Arrival.Delay.in.Minutes ~ satisfaction,
  data = train,
  FUN = mean,
  na.rm = TRUE
)





"correlation des valeurs numeriques"
# S�lectionner les variables num�riques
variables_num <- train[sapply(train, is.numeric)]

# Calculer les corr�lations
correlations <- cor(
  variables_num,
  use = "complete.obs"
)

# Afficher les corr�lations
round(correlations, 2)

heatmap(
  correlations,
  main = "Matrice de corr�lation",
  col = heat.colors(20)
)
"Attention : corr�lation ne signifie pas causalit�.
"
"Cleanliness Inflight.entertainment     0.75             
Inflight.wifi.service   Ease.of.Online.booking  0.77 
Cleanliness    Seat.comfort  0.76                                     
Inflight.entertainment Seat.comfort 0.74
"
